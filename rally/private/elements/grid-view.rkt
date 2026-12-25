#lang racket/base
;; grid-view (layer 4; primitive; design §12 M7): a spreadsheet's grid over a grid source
;; (grid-source.rkt), virtualized in both directions: only the rows and columns in view are read,
;; drawn or reported to assistive technology, so a million rows cost what thirty do.
;;
;;   (grid-view #:source (grid-source #:rows ... #:columns ... #:cell ...)
;;              #:selection (cell-selection 0 0) #:frozen-rows 1 #:column-widths (hash 0 160)
;;              #:on-select (lambda (sel) ...)            a grid-selection
;;              #:on-edit (lambda (edit) ...)             a cell-edit: put its text in its range
;;              #:on-clear (lambda (range) ...)           Delete: empty the cells of a grid-range
;;              #:on-column-resize (lambda (col width) ...)
;;              (grid-view-selected-range gv)    the cells selected, grown so that they cut no merged cell
;;              #:row-height 24, 'content or (lambda (row) ...)   #:on-row-resize (lambda (row height) ...)
;;              #:on-scroll (lambda (range) ...)          after other cells came into view: the grid-range of those that show below
;;                                                        the frozen rows, in part too; #f when there are none
;;              #:on-draft (lambda (text-or-#f) ...)      the cell editor's text as it changes
;;              #:on-key (lambda (key-event) ...)         a key the grid does not use; #t if it was used
;;              #:drag-cells (lambda (what range) ...)    what the selection drags; #:drop-cells a grid-drop (below)
;;              #:on-column-move (lambda (first last before) ...)   selected columns were dragged by a heading; #f refuses
;;              #:column-menu (lambda (col) ...)          a heading's menu: a list of actions, a menu or #f
;;              #:on-row-add (lambda (col text) ...)      text for a new row, typed in the line after the last
;;              )
;;
;; It shows the source's cells with column letters across the top and row numbers down the side
;; (#:headings? #f hides both), header rows in a medium weight, row headers shaded and section rows
;; as a band. #:frozen-rows rows stay at the top while the rest scroll. Columns are #:column-width
;; wide unless #:column-widths says otherwise; dragging a heading's right edge resizes a column and a
;; double click there fits it to the text in view. It scrolls by pixels, so the first row and column in view
;; may show in part, under the headings and the frozen rows; the keys bring the active cell fully into view.
;;
;; The selection is a rectangle with an active cell (grid-source.rkt's grid-selection). The keys
;; (the Tables design §5.2, modern conventions):
;;   arrows, Shift-arrows        move the active cell; extend the selection
;;   Mod-arrows (Shift)          to the edge of the data, as spreadsheets do (and extend)
;;   Home, End, Mod-Home, Mod-End  the row's first and last cell; the table's first and last
;;   Page Up, Page Down          a screen of rows;  Tab, Shift-Tab: the next and previous cell
;;   Mod-A                       every cell;  Delete, Backspace: on-clear with the selection
;;   Return                      edit the active cell, keeping its text
;;   typing                      edit the active cell, replacing its text (an input method's too)
;; and while a cell is being edited, in an editor drawn over the cell:
;;   Return, Shift-Return        commit and move down or up;  Tab, Shift-Tab: commit, move right, left
;;   Mod-Return                  commit the text to every selected cell
;;   Alt-Return                  a line break in the cell;  Escape: cancel
;;   the pointer in it           the caret, a word, all of it at a third click, a selection by dragging; a press on
;;                               the selection drags its text, and text dropped there goes in (rally #337)
;;   the field's keys            text-field.rkt's: the caret, the selection, Mod-C, Mod-V, Mod-Z ...
;; A shortcut the editor does not use commits the edit and goes on to the application (Mod-S saves
;; what was typed). A click elsewhere, or the focus leaving the grid, commits too.
;;
;; Like every control, it reports changes through its callbacks and does not change the data: an
;; edit is a cell-edit handed to on-edit, which updates the application's model and gives the grid a
;; change of the source's #:revision (or a new source) to show it. With no on-edit the grid is read-only. Selection, scroll and
;; column widths are the grid's own unless bound to signals (one way: the callbacks report them).
;;
;;   (grid-view-selection el)  (grid-view-active-cell el): the cell typing edits, (row . column) or #f
;;   (grid-view-editing? el)  (grid-view-draft el)
;;   (grid-view-begin-edit! el [text])  (grid-view-set-draft! el text)  (grid-view-commit! el #:all? b)
;;   (grid-view-cancel-edit! el)  (grid-view-scroll-to! el row col)  (grid-view-top el)  (grid-view-left el)
;;   (grid-view-cell-rect el row col)  (grid-view-visible-rows el)  (grid-view-column-width el col)
;;
;; With #:on-row-add there is one more line under the last row, for a new one (rally #107). To the grid it is a row like
;; the others, one past the source's last, which can be selected alone and typed in; the source is never asked for it.
;;
;; Element style parts ('grid-view): 'gridline (border: the lines between cells), 'heading (the
;; letters and numbers), 'heading-selected (those of the selection), 'header (a header row's cells),
;; 'row-header, 'section, 'selected (selected cells), 'active (the active cell's ring when the grid
;; has no focus; with it, the focus colour), 'editor and 'editor-selection (the cell editor).
;; Accessibility: role 'grid with its row and column counts; the rows in view are 'row nodes holding
;; 'cell nodes (and 'column-header and 'row-header ones), each with its row and column index, the
;; actions 'select and, when editable, 'set-value.
(require racket/contract/base racket/match racket/math racket/string racket/list
         "../base/geom.rkt" "../drawing/gfx.rkt" "../tree/element.rkt" "../tree/semantics.rkt" "../tree/action.rkt" "../runtime/element-services.rkt" "../mechanisms/input.rkt" "paste.rkt" "text-drag.rkt" "../tree/drag.rkt"
         "../mechanisms/grid-source.rkt" "../base/row-scroll.rkt" (only-in "../tree/signal.rkt" signal-observe! signal-peek) "../base/field-model.rkt" (only-in "../mechanisms/accessibility.rkt" vnode) "../paint-kit/scroll-bar.rkt" (only-in "../base/words.rkt" word) (only-in "../runtime/menu-service.rkt" menu-service-make)
         (only-in "../drawing/color.rkt" color-with-alpha rgba?) (only-in "../drawing/theme.rkt" theme-color) "../drawing/text-style.rkt" "../drawing/text-layout.rkt"
         (only-in "../drawing/look.rkt" text-size fit-text draw-label! box-pad-x)
         "../paint-kit/base.rkt" (only-in "text-field.rkt" draw-text-input! text-input-edit text-input-key text-input-arrow text-input-scroll text-input-hit text-input-on-selection? text-input-press text-input-drag line-break-symbols))
(define index/c exact-nonnegative-integer?)
;; Where a drop goes: a cell, or before a row or a column, which may be one past the last.
(define grid-place/c
  (or/c (list/c 'cell index/c index/c) (list/c 'before-row index/c) (list/c 'before-column index/c)))
(provide grid-view grid-view-type grid-view-style-names grid-place/c
         (contract-out
          [rename make-grid-drop grid-drop
                  (-> #:over (-> drop-event? grid-place/c (or/c #f drop-action/c))
                      #:on-drop (-> drop-event? drop-action/c grid-place/c any)
                      grid-drop?)]
          [grid-drop? (-> any/c boolean?)]
          [grid-view? (-> any/c boolean?)]
          [grid-view-selection (-> grid-view? (or/c #f grid-selection?))]
          [grid-view-selected-range (-> grid-view? (or/c #f grid-range?))]
          [grid-view-active-cell (-> grid-view? (or/c #f (cons/c index/c index/c)))]
          [grid-view-select! (-> grid-view? any/c boolean?)]
          [grid-view-editing? (-> grid-view? boolean?)]
          [grid-view-draft (-> grid-view? (or/c #f string?))]
          [grid-view-begin-edit! (->* (grid-view?) ((or/c #f string?)) boolean?)]
          [grid-view-set-draft! (-> grid-view? string? boolean?)]
          [grid-view-commit! (->* (grid-view?) (#:all? boolean?) void?)]
          [grid-view-cancel-edit! (-> grid-view? void?)]
          [grid-view-scroll-to! (-> grid-view? index/c index/c void?)]
          [grid-view-top (-> grid-view? index/c)]
          [grid-view-left (-> grid-view? index/c)]
          [grid-view-text-at (-> grid-view? index/c index/c string?)]
          [grid-view-edit-text-at (-> grid-view? index/c index/c string?)]
          [grid-view-row-label (-> grid-view? index/c string?)]
          [grid-view-takes-text? (-> grid-view? index/c index/c boolean?)]
          [grid-view-visible-rows (-> grid-view? exact-positive-integer?)]
          [grid-view-column-width (-> grid-view? index/c (>/c 0))]
          [grid-view-cell-rect (-> grid-view? index/c index/c (or/c #f rect?))]))

(define pad 6)          ; a cell's text inset
(define pad-y 3)        ; and above and below it, where it has a style
(define edge-grab 4)    ; how near a heading's right edge the pointer resizes the column
(define min-column 16)
(define min-row 10)

;; ---- the table and its geometry --------------------------------------------------------------------

(define (src el) (property el 'source))
;; While the grid is in a window, a change of its source's data (the source's revision, grid-source.rkt) asks for
;; a frame, which reads the cells in view again. Called where the source is read for a frame, so a new source
;; is followed in place of the old.
(define (follow! el)
  (define source (src el))
  (unless (eq? source (grid-state-followed (state el)))
    (set-grid-state-followed! (state el) source)
    (define revision (grid-source-revision source))
    (define (seen!) (set-grid-state-seen-revision! (state el) (and revision (signal-peek revision))))
    (define (heard _)
      (seen!)
      (invalidate! el '(measure paint accessibility)))
    (seen!)
    (link! el 'source
           (lambda ()
             ;; a grid that comes back into a window catches up with what changed while it was out
             (when (and revision (not (equal? (signal-peek revision) (grid-state-seen-revision (state el)))))
               (heard #f))
             (define stop (and revision (signal-observe! revision heard)))
             (lambda () (when stop (stop)))))))
;; The source's rows, and the grid's: one more where a new row is typed.
(define (data-rows el) (grid-source-rows (src el)))
(define (nrows el) (+ (data-rows el) (if (adds-rows? el) 1 0)))
(define (adds-rows? el) (and (property el 'on-row-add) (positive? (ncols el))))
(define (new-row? el r) (and (adds-rows? el) (= r (data-rows el))))
;; What the source says of a row, and what is so of the line for a new one.
(define (grid-view-text-at el r c) (if (new-row? el r) "" (grid-source-cell (src el) r c)))
;; What an edit of the cell begins with.
(define (grid-view-edit-text-at el r c) (if (new-row? el r) "" (grid-source-cell-edit-text (src el) r c)))
(define (kind-at el r c) (if (new-row? el r) 'plain (grid-source-cell-kind (src el) r c)))
(define (align-at el r c) (if (new-row? el r) 'start (grid-source-align (src el) r c)))
(define (grid-view-row-label el r) (if (new-row? el r) "+" (grid-source-row-label (src el) r)))
(define (row-name el r) (if (new-row? el r) (word 'new-row) (grid-source-row-label (src el) r)))
(define (grid-view-takes-text? el r c)
  (or (new-row? el r) (and (property el 'on-edit) (grid-source-editable? (src el) r c))))
(define (ncols el) (grid-source-columns (src el)))
;; ---- what it keeps ----------------------------------------------------------------------------------
;; What is the person's, which goes with them to an element made in place of this one (#:keeps): where the grid is scrolled to, and the
;; edit. top and left are the first row and column in view, down and across how much of each is out of it, in pixels and parts of one
;; (a trackpad moves by less than a pixel at a time). The place is kept by row and column, so that one resized before them leaves the
;; view where it is. It is read through place and scroll-x (geometry.rkt), which keep to what there is to scroll now.
(struct kept (top left down across edit))
(define nothing-kept (kept 0 0 0 0 #f))
(define (kept-of el) (element-datum el 'kept nothing-kept))
(define (keep! el k) (hash-set! (element-data el) 'kept k))
(define (keep-rows! el top down) (keep! el (struct-copy kept (kept-of el) [top top] [down down])))
(define (keep-columns! el left across) (keep! el (struct-copy kept (kept-of el) [left left] [across across])))
(define (keep-edit! el e) (keep! el (struct-copy kept (kept-of el) [edit e])))
;; A cell being edited: its row and column, the text and its caret as a field-state, and whether it is a new row that is typed.
(struct draft (row column field new?))
;; A range of the grid's own that is dragged: its data, where in it the press was, and how large it is.
(struct range-out (data down across rows columns))

;; Everything else, which is the element's own. Each is #f while there is nothing to say.
(struct grid-state
  (;; the source, and what was reckoned from it: kept until something that it was reckoned from is another
   followed         ; the source that is followed
   seen-revision    ; and its revision, as last read
   measures         ; (cons key heights): the rows measured by their content, a hasheqv from row to height
   laid             ; styled cells' text laid out, by what it is made of
   bars             ; (cons key (cons down? across?)): which scroll bars are there
   grown            ; (cons key range): the selection grown so that it cuts no merged cell
   reported         ; the range that #:on-scroll was last told
   lane             ; (row . column) that the move into a merged cell was to
   ;; the editor
   composition      ; (vector text start length), what an input method is composing
   edit-scroll      ; how far its text is scrolled
   affinity         ; 'before or 'after: the side of a line's turn that the caret is on
   selection-drawn? ; whether its selection was drawn, which a press can then drag
   ;; the pointer
   drag             ; (vector kind ...) while it is down: 'cells, 'columns, 'rows, 'text, 'resize or 'resize-row
   cells-held       ; (cons event drag), from a press that may drag the selection until it moves or is let go
   cells-out        ; a range-out: the range on its way
   cells-drop)      ; the place marked for a drop
  #:mutable #:authentic)
(define (new-grid-state) (grid-state #f #f #f (make-hash) #f #f #f #f #f #f 'after #f #f #f #f #f))
(define (state el)
  (define data (element-data el))
  (or (hash-ref data 'grid #f)
      (let ([st (new-grid-state)]) (hash-set! data 'grid st) st)))
(define (row-h el) (let ([h (property el 'row-height)]) (if (real? h) h (look-ref (element-look el) 'control-height 24))))   ; a row's, where nothing says another
(define (headings? el) (property el 'headings?))
(define (heading-h el) (if (headings? el) (row-h el) 0))
(define (frozen el) (min (property el 'frozen-rows) (data-rows el)))
(define (body-top el) (+ (heading-h el) (heights el 0 (frozen el))))
(define (full-w el) (rect-w (element-bounds el)))
(define (full-h el) (rect-h (element-bounds el)))

;; ---- how high rows are (rally #105) -----------------------------------------------------------------
;; #:row-height is a number, 'content (as high as what is in the row's cells, at least a usual row), or a procedure from a
;; row to either, or #f for a usual one. Nothing adds up the heights of all the rows: the view is kept as a row and how much of
;; it is scrolled out, and found from there (base/row-scroll.rkt), so only rows in view or passed on the way are asked.

;; -> a procedure from a row of the grid to its height
(define (height-of el)
  (define asked (property el 'row-height))
  (define usual (row-h el))
  (cond
    [(or (not asked) (real? asked)) (lambda (r) usual)]
    [else
     (define n (data-rows el))
     (define measured (measures el))
     (lambda (r)
       (define h (cond [(>= r n) #f] [(procedure? asked) (asked r)] [else asked]))
       (cond [(not h) usual]
             [(eq? h 'content) (hash-ref! measured r (lambda () (content-height el r)))]
             [(and (rational? h) (positive? h)) h]
             [else (raise-arguments-error 'grid-view "#:row-height did not give a height, a number more than 0, 'content or #f" "row" r "it gave" h)]))]))
;; How high rows from up to to are together.
(define (heights el from to)
  (define asked (property el 'row-height))
  (if (or (not asked) (real? asked))
      (* (max 0 (- to from)) (row-h el))
      (let ([height (height-of el)]) (for/sum ([r (in-range from to)]) (height r)))))
;; The heights that were measured, by row: kept until the data, a column's width or the font is another.
(define (data-now el) (let ([revision (grid-source-revision (src el))]) (cons (src el) (and revision (signal-peek revision)))))
(define (measures el)
  (define key (list (data-now el) (ncols el) (property el 'column-width) (property el 'column-widths) (look-ref (element-look el) 'font) (row-h el)))
  (define kept (grid-state-measures (state el)))
  (cond [(and kept (equal? (car kept) key)) (cdr kept)]
        [else (define rows (make-hasheqv)) (set-grid-state-measures! (state el) (cons key rows)) rows]))
;; Only a cell with a style can ask for more than a usual row. One merged over several rows asks for nothing.
(define (content-height el r)
  (define s (src el))
  (define n (ncols el))
  (define merges (row-merges el r))
  (for/fold ([h (row-h el)]) ([c (in-range n)])
    (define st (grid-source-cell-style s r c))
    (define m (and st (merge-of merges r c)))
    (cond
      [(or (not st) (and m (not (and (= (grid-range-top m) (grid-range-bottom m)) (= c (grid-range-left m)))))) h]
      [else
       (define w (if m (- (columns-before el (add1 (grid-range-right m))) (columns-before el c)) (col-w el c)))
       (max h (+ (* 2 pad-y) (exact-ceiling (styled-height el (grid-view-text-at el r c) (cell-font el r c st) (- w (* 2 pad)) st))))])))

;; ---- styled cells (rally #105) ---------------------------------------------------------------------
;; A cell without a style is drawn as a label, as every cell was. One with a style may have lines under and through its text,
;; a ground behind it, and be wrapped: its text is laid out by paragraph and drawn line by line.

(define (style-at el r c) (and (not (new-row? el r)) (grid-source-cell-style (src el) r c)))
(define (cell-color el v) (if (symbol? v) (theme-color (element-theme el) v) v))
(define (kind-look el kind) (case kind [(header row-header section) (element-look el kind)] [else #f]))
(define (cell-font el r c st)
  (define font (look-ref (element-look el) 'font))
  (define kl (kind-look el (kind-at el r c)))
  (text-style-font (if kl (look-ref kl 'font font) font) (cell-style-text st)))
;; The paragraphs of t, each laid out: in width w where the style wraps, else on one line. Kept by what they are made of.
(define (cell-layouts el t font w st)
  (define wrap? (cell-style-wrap? st))
  (define kept (grid-state-laid (state el)))
  (when (> (hash-count kept) 1024) (hash-clear! kept))
  (hash-ref! kept (list t font (and wrap? w))
             (lambda ()
               (for/list ([p (in-list (if wrap? (regexp-split #rx"\r\n|[\n\r\u2028\u2029]" t) (list (display-text t))))])
                 (lay-out-text (list (styled-run p font "black")) #:width (and wrap? (max 1 w)))))))
(define (styled-height el t font w st) (for/sum ([l (in-list (cell-layouts el t font w st))]) (text-layout-height l)))
;; t in the box of a cell, in ink.
(define (draw-styled! el g t x y cw rh font ink align st)
  (define room (max 0 (- cw (* 2 pad))))
  (define layouts (cell-layouts el (if (cell-style-wrap? st) t (fit-text (display-text t) room font)) font room st))
  (define high (for/sum ([l (in-list layouts)]) (text-layout-height l)))
  (define text (cell-style-text st))
  (define ground (text-style-background text))
  (define (draw)
    (for/fold ([top (+ y (max 0 (floor (case (cell-style-vertical-align st)
                                         [(top) pad-y] [(bottom) (- rh high pad-y)] [else (/ (- rh high) 2)]))))])
              ([l (in-list layouts)])
      (for ([ln (in-list (text-layout-lines l))] [i (in-naturals)])
        (define w (layout-line-width ln))
        (define left (floor (+ x pad (case align [(end) (- room w)] [(center) (/ (- room w) 2)] [else 0]))))
        (define line-y (+ top (layout-line-top ln)))
        (define base (+ line-y (- (layout-line-baseline ln) (layout-line-top ln))))
        (when ground (fill-rect! g (cell-color el ground) left line-y w (layout-line-height ln)))
        (draw-text-layout-line! g (text-layout-in-ink l ink) i (- left (layout-line-x ln)) line-y)
        (when (memq (text-style-underline text) '(line wavy)) (fill-rect! g ink left (+ (floor base) 2) w 1))
        (when (eq? (text-style-strike text) 'line) (fill-rect! g ink left (floor (- base (* 0.25 (layout-line-height ln)))) w 1)))
      (+ top (text-layout-height l)))
    (void))
  (unless (string=? t "")
    (if (> high rh) (call-with-clip g x y cw rh draw) (draw))))

;; ---- merged cells (rally #105) ---------------------------------------------------------------------
;; A merged range is one cell, its top left one: that is what is selected, edited, drawn and told to a screen reader, wherever
;; in the range the pointer is. The source is asked for those in view, and for the one that a cell is in.

(define (merges? el) (grid-source-merges? (src el)))
;; The merged ranges of the source that touch range, inside the table and of more than one cell. The source may give others too.
(define (merges-in el top left bottom right)
  (define last-r (sub1 (data-rows el))) (define last-c (sub1 (ncols el)))
  (cond
    [(or (not (merges? el)) (> top last-r) (> left last-c) (> top bottom) (> left right)) '()]
    [else
     (for*/list ([m (in-list (grid-source-merges (src el) (grid-range top left (min bottom last-r) (min right last-c))))]
                 #:when (and (<= (grid-range-top m) (min bottom last-r)) (<= top (grid-range-bottom m))
                             (<= (grid-range-left m) (min right last-c)) (<= left (grid-range-right m)))
                 [in (in-value (grid-range (grid-range-top m) (grid-range-left m) (min last-r (grid-range-bottom m)) (min last-c (grid-range-right m))))]
                 #:when (> (grid-range-count in) 1))
       in)]))
(define (merge-of merges r c) (for/first ([m (in-list merges)] #:when (grid-range-contains? m r c)) m))
(define (merged el r c) (merge-of (merges-in el r c r c) r c))
(define (row-merges el r) (merges-in el r 0 r (max 0 (sub1 (ncols el)))))
;; Whether another cell stands for this one.
(define (covered? el r c) (let ([m (merged el r c)]) (and m (not (and (= r (grid-range-top m)) (= c (grid-range-left m)))))))
;; Those in view: a hash from a row in view to the ones that it has a part of.
(define settled-merges (make-parameter #f))
(define (merges-shown el)
  (or (settled-merges)
      (let ([rows (if (merges? el) (shown-rows el) '())] [cols (if (merges? el) (shown-columns el) '())])
        (define-values (frozen-rows body-rows) (partition (lambda (r) (< r (frozen el))) rows))
        (define found
          (if (null? cols)
              '()
              (append* (for/list ([rs (in-list (list frozen-rows body-rows))] #:when (pair? rs))
                         (merges-in el (car rs) (car (first cols)) (last rs) (car (last cols)))))))
        (for*/fold ([h (hasheqv)]) ([m (in-list (remove-duplicates found))] [r (in-list rows)]
                                    #:when (<= (grid-range-top m) r (grid-range-bottom m)))
          (hash-update h r (lambda (ms) (cons m ms)) '())))))
(define (merge-shown-at el r c) (merge-of (hash-ref (merges-shown el) r '()) r c))
;; The whole of m in the view's coordinates. One that goes over the edge of the frozen rows is drawn in two parts, each cut at
;; that edge: where its frozen part is, and where the part that scrolls is.
(define (merge-rect el m frozen-part?)
  (match-define (grid-range top left bottom right) m)
  (define f (frozen el))
  (define end (add1 bottom))
  (define above (if (< top f) (heights el top (min f end)) 0))          ; how much of it the frozen rows are
  (define body-start (if (> end f) (row-line el (max f top)) 0))
  (define body (if (> end f) (- (row-line el end) body-start) 0))
  (rect (- (+ (gutter-w el) (columns-before el left)) (exact-round (scroll-x el)))
        (if (and frozen-part? (< top f)) (+ (heading-h el) (heights el 0 top)) (- body-start above))
        (- (columns-before el (add1 right)) (columns-before el left))
        (+ above body)))

;; The scroll bars (rally #106) are strips along the right (under direction 'rtl the left) and bottom edges, there when the rows or the
;; columns do not all fit, and the cells have what is left: view-w by view-h. Whether each is needed turns
;; on the other, so it is settled in one place, and kept until something it reckons with changes.
(define bar-size 10)
(define (body-n el) (max 0 (- (nrows el) (frozen el))))
(define (body-height el) (let ([height (height-of el)] [f (frozen el)]) (lambda (i) (height (+ f i)))))
;; Whether the rows under the frozen ones all fit in a view of height h; one alone always does.
(define (rows-fit? el h)
  (define n (body-n el)) (define height (body-height el))
  (or (<= n 1)
      (let loop ([i 0] [left (max 0 (- h (body-top el)))])
        (cond [(< left 0) #f] [(= i n) #t] [(= left 0) #f] [else (loop (add1 i) (- left (height i)))]))))
(define (all-columns-w el) (+ (gutter-w el) (columns-before el (ncols el))))
;; How wide the first n columns are.
(define (columns-before el n)
  (define w (property el 'column-width))
  (+ (* w n) (for/sum ([(c cw) (in-hash (property el 'column-widths))] #:when (< c n)) (- cw w))))
(define (bars el)
  (define W (full-w el)) (define H (full-h el))
  (define key (list W H (nrows el) (ncols el) (frozen el) (row-h el) (property el 'row-height) (data-now el) (headings? el) (gutter-w el)
                    (property el 'column-width) (property el 'column-widths)))
  (define kept (grid-state-bars (state el)))
  (cond
    [(and kept (equal? (car kept) key)) (cdr kept)]
    [else
     (define cols-w (all-columns-w el))
     (define (down? h) (not (rows-fit? el h)))
     (define (across? w) (> cols-w w))
     (define down0 (down? H))
     (define across0 (across? (if down0 (- W bar-size) W)))
     (define down (or down0 (and across0 (down? (- H bar-size)))))
     (define across (or across0 (and down (across? (- W bar-size)))))
     (define v (cons down across))
     (set-grid-state-bars! (state el) (cons key v))
     v]))
;; A paint asks for the view's size and its rows for every cell it draws: it settles both once.
(define settled-bars (make-parameter #f))
(define settled-rows (make-parameter #f))
(define (bar-down? el) (car (or (settled-bars) (bars el))))
(define (bar-across? el) (cdr (or (settled-bars) (bars el))))
(define (view-w el) (- (full-w el) (if (bar-down? el) bar-size 0)))
(define (view-h el) (- (full-h el) (if (bar-across? el) bar-size 0)))
;; Where the view starts across the grid. All that follows reckons x from there; events are brought into it as they
;; come in (view-x-of), and what is told to others taken out of it. The columns run from the left either way.
(define (view-x el) (if (and (eq? (property el 'direction) 'rtl) (bar-down? el)) bar-size 0))
(define (view-x-of el e) (- (event-x e) (view-x el)))

;; The gutter fits the longest row number.
(define (gutter-w el)
  (cond
    [(not (headings? el)) 0]
    [else
     (define n (data-rows el))
     (define label (if (zero? n) "0" (grid-source-row-label (src el) (sub1 n))))
     (define-values (tw th) (text-size label (look-ref (element-look el) 'font)))
     (max 32 (+ (exact-ceiling tw) (* 2 pad)))]))

(define (grid-view-column-width el c)
  (hash-ref (property el 'column-widths) c (lambda () (property el 'column-width))))
(define col-w grid-view-column-width)

(define (rows-room el) (max (row-h el) (- (view-h el) (body-top el))))
(define (columns-room el) (max 0 (- (view-w el) (gutter-w el))))
(define (most-x el) (max 0 (- (columns-before el (ncols el)) (columns-room el))))
;; -> the first row in view, counted from the first under the frozen ones, and how much of it is out of view
(define (place el)
  (settle (max 0 (- (kept-top (kept-of el)) (frozen el))) (kept-down (kept-of el)) (body-n el) (body-height el) (rows-room el)))
;; How many rows fit whole from row i down (way 1) or above it (-1), counted on past the table's end in usual rows: a page.
(define (page-rows el i way)
  (define n (body-n el)) (define height (body-height el))
  (let loop ([j (if (= way 1) i (sub1 i))] [left (max 0 (- (view-h el) (body-top el)))] [count 0])
    (cond [(< -1 j n) (define h (height j))
                      (if (<= h left) (loop (+ j way) (- left h) (add1 count)) (max 1 count))]
          [else (max 1 (+ count (exact-floor (/ left (row-h el)))))])))
(define (grid-view-visible-rows el) (let-values ([(i _shift) (place el)]) (page-rows el i 1)))   ; how many below the frozen ones fit whole
(define (scroll-x el)
  (define c (min (kept-left (kept-of el)) (max 0 (sub1 (ncols el)))))
  (max 0 (min (most-x el) (+ (columns-before el c) (min (col-w el c) (kept-across (kept-of el)))))))
;; What is drawn, and what the pointer is on, is at whole pixels: the first column there, with how much of it is out of the
;; view; and the rows, below.
(define (first-column el [x (exact-round (scroll-x el))])
  ;; from the column kept as the first, which is the one unless the view reached the end of the columns
  (define from (min (kept-left (kept-of el)) (max 0 (sub1 (ncols el)))))
  (let loop ([c from] [out (- x (columns-before el from))])
    (cond [(and (< out 0) (> c 0)) (loop (sub1 c) (+ out (col-w el (sub1 c))))]
          [(and (< c (sub1 (ncols el))) (>= out (col-w el c))) (loop (add1 c) (- out (col-w el c)))]
          [else (values c (max 0 out))])))
(define (grid-view-top el)
  (or (for/first ([p (in-list (rows-shown el))] #:when (>= (placed-row-index p) (frozen el))) (placed-row-index p))
      (let-values ([(i _shift) (place el)]) (+ (frozen el) i))))
(define (grid-view-left el) (let-values ([(c out) (first-column el)]) c))

;; The rows drawn, as placed-rows of row-scroll.rkt, y in the view: the frozen ones, then those that show below them.
(define (rows-shown el)
  (or (settled-rows)
      (let ([height (height-of el)] [f (frozen el)] [top (body-top el)])
        (define-values (i shift) (place el))
        (define-values (frozen-rows _y)
          (for/fold ([acc '()] [y (heading-h el)]) ([r (in-range f)])
            (define h (height r))
            (values (cons (placed-row r y h) acc) (+ y h))))
        (append (reverse frozen-rows)
                (for/list ([p (in-list (rows-from i (exact-round shift) (body-n el) (body-height el) (max 0 (- (view-h el) top))))])
                  (placed-row (+ f (placed-row-index p)) (+ top (placed-row-y p)) (placed-row-height p)))))))
(define (shown-rows el) (map placed-row-index (rows-shown el)))
(define (row-shown el r) (findf (lambda (p) (= (placed-row-index p) r)) (rows-shown el)))
(define (row-bottom p) (+ (placed-row-y p) (placed-row-height p)))
;; The columns drawn and their x: from left while they start inside the view.
(define (shown-columns el)
  (define w (view-w el))
  (define-values (left out) (first-column el))
  (let loop ([c left] [x (- (gutter-w el) out)] [acc '()])
    (if (or (>= c (ncols el)) (>= x w))
        (reverse acc)
        (loop (add1 c) (+ x (col-w el c)) (cons (cons c x) acc)))))

(define (column-x el c)
  (for/first ([p (in-list (shown-columns el))] #:when (= (car p) c)) (cdr p)))
(define (grid-view-cell-rect el r c)
  (define inside (cell-rect el r c))
  (and inside (rect-translate inside (view-x el) 0)))
;; The cell's box, or #f where none of it is in view; of a merged one, all of it, as the part that r is in is placed.
(define (cell-rect el r c)
  (define m (merged el r c))
  (cond
    [m (and (for/or ([r (in-list (shown-rows el))]) (<= (grid-range-top m) r (grid-range-bottom m)))
            (for/or ([p (in-list (shown-columns el))]) (<= (grid-range-left m) (car p) (grid-range-right m)))
            (merge-rect el m (< r (frozen el))))]
    [else
     (define p (row-shown el r))
     (define x (and p (column-x el c)))
     (and x (rect x (placed-row-y p) (col-w el c) (placed-row-height p)))]))

;; What is at (x, y): (values what row column), what being 'cell, 'column-heading, 'row-heading,
;; 'corner or #f. With clamp?, a point past the cells gives the nearest (a drag that left the grid).
(define (hit el x y #:clamp? [clamp? #f])
  (define n (nrows el)) (define m (ncols el))
  (define-values (left across) (first-column el))
  (define r (if (< y (heading-h el)) 'heading (row-at el y)))
  (define c
    (cond [(< x (gutter-w el)) 'gutter]
          [else (let loop ([c left] [at (- (gutter-w el) across)])
                  (cond [(>= c m) (if clamp? (sub1 m) #f)]
                        [(< x (+ at (col-w el c))) c]
                        [else (loop (add1 c) (+ at (col-w el c)))]))]))
  (define (fix-r v) (if (and (exact-integer? v) (>= v n)) (and clamp? (sub1 n)) v))
  (define r* (fix-r r))
  (cond
    [(or (zero? n) (zero? m)) (values #f #f #f)]
    [(and (eq? r* 'heading) (eq? c 'gutter)) (values 'corner #f #f)]
    [(eq? r* 'heading) (if c (values 'column-heading #f c) (values #f #f #f))]
    [(eq? c 'gutter) (if r* (values 'row-heading r* #f) (values #f #f #f))]
    [(and r* c) (values 'cell r* c)]
    [else (values #f #f #f)]))

;; The row at y in the view, below the headings; past those in view the ones that would be there, for a drag that left the
;; grid, and one past the last below them all.
(define (row-at el y)
  (define shown (rows-shown el))
  (or (for/first ([p (in-list shown)] #:when (< y (row-bottom p))) (placed-row-index p))
      (let ([n (nrows el)] [height (height-of el)])
        (let loop ([r (if (pair? shown) (add1 (placed-row-index (last shown))) 0)]
                   [bottom (if (pair? shown) (row-bottom (last shown)) (heading-h el))])
          (if (or (>= r n) (< y (+ bottom (height r)))) r (loop (add1 r) (+ bottom (height r))))))))
;; The row whose lower edge is near y, or #f: where it is dragged higher, in the row numbers.
(define (row-edge-at el x y)
  (and (property el 'on-row-resize) (headings? el) (<= 0 x) (< x (gutter-w el)) (> y (heading-h el)) (not (on-bar? el x y))
       (for/first ([p (in-list (rows-shown el))]
                   #:when (and (<= (abs (- y (row-bottom p))) edge-grab) (not (new-row? el (placed-row-index p)))
                               (or (< (placed-row-index p) (frozen el)) (> (row-bottom p) (body-top el)))))
         (placed-row-index p))))

;; The column whose heading's right edge is near x, or #f.
(define (edge-at el x)
  (for/first ([p (in-list (shown-columns el))]
              #:when (let ([edge (+ (cdr p) (col-w el (car p)))])
                       (and (> edge (gutter-w el)) (<= (abs (- x edge)) edge-grab))))
    (car p)))

;; ---- scrolling ---------------------------------------------------------------------------------------

;; go: the place there is, and row-scroll.rkt's n, height and room -> the place to go to
(define (move-rows! el go)
  (define-values (i0 shift0) (place el))
  (define-values (i shift) (go i0 shift0 (body-n el) (body-height el) (rows-room el)))
  (keep-rows! el (+ (frozen el) i) shift)
  (unless (and (= i i0) (= (exact-round shift) (exact-round shift0)))
    (invalidate! el '(paint accessibility))
    (report-scroll! el)))
(define (scroll-by-y! el dy) (move-rows! el (lambda (i shift n height room) (settle i (+ shift dy) n height room))))
(define (scroll-rows! el by)
  (move-rows! el (lambda (i shift n height room) (if (< (+ i by) 0) (values 0 0) (settle (+ i by) shift n height room)))))
(define (scroll-to-x! el x)
  (define before (exact-round (scroll-x el)))
  (define to (max 0 (min x (most-x el))))
  (define-values (c out) (first-column el to))
  (keep-columns! el c out)
  (unless (= before (exact-round (scroll-x el)))
    (invalidate! el '(paint accessibility))
    (report-scroll! el)))
;; Tells the application which cells are in view, when they are others than it was last told. Before the first layout there
;; are none to speak of.
(define (report-scroll! el)
  (when (and (property el 'on-scroll) (not (rect-empty? (element-bounds el))))
    (define rows (filter (lambda (r) (>= r (frozen el))) (shown-rows el)))
    (define columns (map car (shown-columns el)))
    (define range (and (pair? rows) (pair? columns) (grid-range (first rows) (first columns) (last rows) (last columns))))
    (unless (equal? range (grid-state-reported (state el)))
      (set-grid-state-reported! (state el) range)
      (run-callback! el 'on-scroll range))))
;; A leaf's layout; the size may be another, or the rows and columns.
(define (lay-out el c)
  (element-after-layout! el (lambda () (report-scroll! el)))
  (constraints-clamp c (intrinsic el)))

;; As little as shows the whole cell; one wider than the view shows its start.
(define (grid-view-scroll-to! el r c)
  ;; from start to start + extent, in a view of room at `at`: where the view goes, or #f
  (define (least at room start extent)
    (cond [(or (< start at) (> extent room)) (and (not (= start at)) start)]
          [(> (+ start extent) (+ at room)) (- (+ start extent) room)]
          [else #f]))
  (define i (- (min r (sub1 (nrows el))) (frozen el)))
  (when (>= i 0)
    (move-rows! el (lambda (top shift n height room) (settle-to-show i top shift n height room))))
  (define x (least (scroll-x el) (columns-room el) (columns-before el c) (col-w el c)))
  (when x (scroll-to-x! el x)))

;; The bars. A page is what fits less a little of what was in view: a row down the side, a column's width along the bottom.
;; Down the side it counts rows (rows-seen), so it needs the height of none but those in view.
(define (part-of n of) (if (zero? of) 0 (/ n of)))
(define (down-bar el)
  (define (track) (- (view-h el) (body-top el)))
  (scroll-bar 'vertical track
              (lambda ()
                (define-values (i shift) (if (bar-down? el) (place el) (values 0 0)))
                (define seen (and (bar-down? el) (rows-seen i (exact-round shift) (body-n el) (body-height el) (max 0 (track)))))
                (and seen (scroll-thumb (track) (cdr seen) (body-n el) (or (scroll-bar-dragged el 'vertical) (car seen)))))
              (lambda (f) (move-rows! el (lambda (_i _shift n height room) (settle-at (max 0 (min 1 f)) n height room))))
              (lambda (way)
                (define-values (i _shift) (place el))
                (scroll-rows! el (* way (max 1 (sub1 (page-rows el i way))))))))
(define (across-bar el)
  (define (track) (- (view-w el) (gutter-w el)))
  (define (page) (max (/ (columns-room el) 2) (- (columns-room el) (property el 'column-width))))
  (scroll-bar 'horizontal track
              (lambda ()
                (and (bar-across? el)
                     (scroll-thumb (track) (columns-room el) (columns-before el (ncols el))
                                   (or (scroll-bar-dragged el 'horizontal) (part-of (exact-round (scroll-x el)) (most-x el))))))
              (lambda (f) (scroll-to-x! el (* f (most-x el))))
              (lambda (way) (scroll-to-x! el (+ (scroll-x el) (* way (page)))))))
;; A press at x y on a bar: -> whether it was (the corner between the two bars is no one's, and taken).
(define (bar-press! el x y)
  (define on-down? (and (bar-down? el) (beside-view? el x)))
  (define on-across? (and (bar-across? el) (>= y (view-h el))))
  (cond [(and on-down? on-across?) #t]
        [on-down? (when (>= y (body-top el)) (scroll-bar-press! el (down-bar el) (- y (body-top el)))) #t]
        [on-across? (when (>= x (gutter-w el)) (scroll-bar-press! el (across-bar el) (- x (gutter-w el)))) #t]
        [else #f]))
(define (beside-view? el x) (or (< x 0) (>= x (view-w el))))
(define (on-bar? el x y)
  (or (and (bar-down? el) (beside-view? el x)) (and (bar-across? el) (>= y (view-h el)))))

;; ---- the selection --------------------------------------------------------------------------------

;; The selection, inside the table as it is now (a table that shrank keeps what still exists).
(define (grid-view-selection el)
  (define s (property el 'selection))
  (and s (within el s)))
;; The cells that are selected: from the active cell to the other end, grown until it cuts no merged cell. Kept, since of whole
;; columns the source is asked about all the rows.
(define (grid-view-selected-range el) (let ([s (grid-view-selection el)]) (and s (selected-range el s))))
(define (selected-range el s)
  (define range (grid-selection-range s))
  (define last-r (last-row el)) (define last-c (max 0 (sub1 (ncols el))))
  (cond
    [(or (not (merges? el)) (new-row? el (grid-range-top range)) (equal? range (grid-range 0 0 last-r last-c))) range]
    [else
     (define key (cons (data-now el) range))
     (define kept (grid-state-grown (state el)))
     (cond [(and kept (equal? (car kept) key)) (cdr kept)]
           [else
            (define g (grid-source-whole-range (src el) range))
            (define grown (struct-copy grid-range g [bottom (min last-r (grid-range-bottom g))] [right (min last-c (grid-range-right g))]))
            (set-grid-state-grown! (state el) (cons key grown))
            grown])]))
;; s inside the table; the line for a new row is in no range but its own cell's.
(define (within el s0)
  (define s (grid-selection-clamp s0 (nrows el) (ncols el)))
  (define last-r (sub1 (data-rows el)))
  (define (new? r) (new-row? el r))
  (cond [(not s) #f]
        [(and (new? (grid-selection-row s)) (new? (grid-selection-end-row s))) (cell-selection (grid-selection-row s) (grid-selection-column s))]
        [(or (new? (grid-selection-row s)) (new? (grid-selection-end-row s)))
         (from-merged el (struct-copy grid-selection s [row (min last-r (grid-selection-row s))] [end-row (min last-r (grid-selection-end-row s))]))]
        [else (from-merged el s)]))
;; s with a merged cell that its active cell is in as the active one.
(define (from-merged el s)
  (match-define (grid-selection r c end-r end-c) s)
  (define m (merged el r c))
  (cond [(not m) s]
        [(grid-range-contains? m end-r end-c) (cell-selection (grid-range-top m) (grid-range-left m))]
        [else (grid-selection (grid-range-top m) (grid-range-left m) end-r end-c)]))
(define (current el)
  (or (grid-view-selection el)
      (and (positive? (nrows el)) (positive? (ncols el)) (from-merged el (cell-selection (frozen-or-0 el) 0)))))
;; The cell typing would edit: the selection's active cell, or the first cell when there is none.
(define (grid-view-active-cell el)
  (define s (current el))
  (and s (cons (grid-selection-row s) (grid-selection-column s))))
(define (frozen-or-0 el) (if (< (frozen el) (nrows el)) (frozen el) 0))

(define (select! el s0 #:scroll-to [at 'end])
  (define s (or (within el s0) s0))
  (set-grid-state-lane! (state el) #f)
  (unless (equal? s (grid-view-selection el))
    (set-uncontrolled! el 'selection s)
    (invalidate! el '(paint accessibility))
    (run-callback! el 'on-select s))
  (if (eq? at 'end)
      (grid-view-scroll-to! el (grid-selection-end-row s) (grid-selection-end-column s))
      (grid-view-scroll-to! el (grid-selection-row s) (grid-selection-column s))))

(define (clamp-r el r) (max 0 (min r (sub1 (nrows el)))))
(define (clamp-c el c) (max 0 (min c (sub1 (ncols el)))))

;; From (r, c) by (dr, dc), or to the edge of the data along that direction (edge?): from a filled
;; cell whose neighbour is filled, the last filled cell of the run; otherwise the next filled cell,
;; or the table's edge. here: the text of the cell it starts in, which for a merged one is not at (r, c).
(define (step el r c dr dc edge? [here (grid-view-text-at el r c)])
  (cond
    [(not edge?) (values (clamp-r el (+ r dr)) (clamp-c el (+ c dc)))]
    [else
     (define (in? r c) (and (< -1 r (data-rows el)) (< -1 c (ncols el))))
     (define (filled? r c) (not (string=? (grid-view-text-at el r c) "")))
     (define-values (nr nc) (values (+ r dr) (+ c dc)))
     (cond
       [(not (in? nr nc)) (values r c)]
       [(and (not (string=? here "")) (filled? nr nc))
        (let loop ([r nr] [c nc])
          (if (and (in? (+ r dr) (+ c dc)) (filled? (+ r dr) (+ c dc))) (loop (+ r dr) (+ c dc)) (values r c)))]
       [else
        (let loop ([r nr] [c nc])
          (if (or (filled? r c) (not (in? (+ r dr) (+ c dc)))) (values r c) (loop (+ r dr) (+ c dc))))])]))

;; A move out of a merged cell starts from its far side, in the row or column that it was come into by: the lane, the place that
;; the move into it was to, kept until something else is selected.
(define (move! el dr dc #:extend? [extend? #f] #:edge? [edge? #f])
  (define s (current el))
  (when s
    (match-define (grid-selection r c _ _) s)
    (cond
      [extend?
       (define-values (from-r from-c) (extend-from el s dr dc))
       (define-values (to-r to-c) (step el from-r from-c dr dc edge?))
       (select! el (grid-selection r c to-r to-c))]
      [else
       (define m (merged el r c))
       (define lane (let ([l (grid-state-lane (state el))]) (if (and l m (grid-range-contains? m (car l) (cdr l))) l (cons r c))))
       (define (side d at near far) (cond [(not m) at] [(> d 0) far] [(< d 0) near] [else at]))
       (define-values (to-r to-c)
         (step el (side dr (car lane) (and m (grid-range-top m)) (and m (grid-range-bottom m)))
               (side dc (cdr lane) (and m (grid-range-left m)) (and m (grid-range-right m)))
               dr dc edge? (if edge? (grid-view-text-at el r c) "")))
       (select! el (cell-selection to-r to-c))
       (when (merged el to-r to-c) (set-grid-state-lane! (state el) (cons to-r to-c)))])))
;; Where the other end of the selection moves from: away from the active cell, the edge of the range as it was grown; back
;; towards it, the near side of the merged cells that the end is in a line with, so that each key changes the range.
(define (extend-from el s dr dc)
  (match-define (grid-selection r c end-r end-c) s)
  (cond
    [(not (merges? el)) (values end-r end-c)]
    [else
     (match-define (grid-range top left bottom right) (selected-range el s))
     (define active (or (merged el r c) (grid-range r c r c)))
     (define (from d end near far first last in-line start stop)
       (cond [(> d 0) (if (>= end far) last (apply max end (map stop in-line)))]
             [(< d 0) (if (<= end near) first (apply min end (map start in-line)))]
             [else end]))
     (values (from dr end-r (grid-range-top active) (grid-range-bottom active) top bottom
                   (if (zero? dr) '() (merges-in el end-r left end-r right)) grid-range-top grid-range-bottom)
             (from dc end-c (grid-range-left active) (grid-range-right active) left right
                   (if (zero? dc) '() (merges-in el top end-c bottom end-c)) grid-range-left grid-range-right))]))

(define (go-to! el r c #:extend? [extend? #f])
  (define s (current el))
  (when s
    (define r* (clamp-r el r)) (define c* (clamp-c el c))
    (select! el (if extend?
                    (grid-selection (grid-selection-row s) (grid-selection-column s) r* c*)
                    (cell-selection r* c*)))))

;; ---- editing ------------------------------------------------------------------------------------

;; The editor's state while a cell is being edited: a draft (state.rkt), or #f. A new row is typed in the
;; line after the last, wherever that has gone since: rows that come meanwhile do not take its text.
(define (edit el)
  (define e (kept-edit (kept-of el)))
  (if (and e (draft-new? e)) (struct-copy draft e [row (data-rows el)]) e))
(define (with-draft e st) (struct-copy draft e [field st]))
(define (grid-view-editing? el) (and (edit el) #t))
(define (grid-view-draft el) (let ([e (edit el)]) (and e (field-text (draft-field e)))))

(define (editable-at? el r c)
  (and (element-enabled? el) (grid-view-takes-text? el r c)))

(define (set-edit! el v)
  (define before (grid-view-draft el))
  (keep-edit! el v)
  (unless v (set-grid-state-composition! (state el) #f) (set-grid-state-edit-scroll! (state el) #f) (forget-drags! el))
  (invalidate! el '(paint accessibility))
  (define after (grid-view-draft el))
  (unless (equal? before after)
    (run-callback! el 'on-draft after)))

;; Starts editing the active cell with text (what its source says it is edited from when #f); #t when it started.
(define (grid-view-begin-edit! el [text #f])
  (define s (current el))
  (cond
    [(grid-view-editing? el) #t]
    [(and s (editable-at? el (grid-selection-row s) (grid-selection-column s)))
     (define r (grid-selection-row s)) (define c (grid-selection-column s))
     (grid-view-scroll-to! el r c)
     (set-edit! el (draft r c (make-field-state (or text (grid-view-edit-text-at el r c)) #:line-breaks 'keep) (new-row? el r)))
     #t]
    [else #f]))

;; The editor's text from outside (a cell bar): starts editing when it is not, keeps the caret at the end.
(define (grid-view-set-draft! el text)
  (cond
    [(grid-view-editing? el)
     (define e (edit el))
     (unless (equal? text (field-text (draft-field e)))
       (set-edit! el (with-draft e (make-field-state text #:line-breaks 'keep))))
     #t]
    [else (grid-view-begin-edit! el text)]))

(define (grid-view-cancel-edit! el) (when (grid-view-editing? el) (set-edit! el #f)))

;; Commits the draft: to the cell it was begun in, or with all? to every selected cell. An unchanged
;; single cell is no edit, and no text is no new row.
(define (grid-view-commit! el #:all? [all? #f])
  (define e (edit el))
  (when e
    (define r (draft-row e)) (define c (draft-column e))
    (define text (field-text (draft-field e)))
    (define s (grid-view-selection el))
    (define range (if (and all? s) (selected-range el s) (grid-range r c r c)))
    (define f (property el 'on-edit))
    ;; a cell that went from under its editor (the rows changed, or it was merged into another), or may no longer be edited, takes no text:
    ;; the edit ends as a cancelled one does
    (define there? (and (not (draft-new? e)) (< r (data-rows el)) (< c (ncols el)) (grid-source-editable? (src el) r c)
                        (not (covered? el r c))))
    ;; the application has the edit before the draft ends, so on-draft's #f finds the new text
    (when (and f there? (or all? (not (string=? text (grid-source-cell-edit-text (src el) r c)))))
      (perform f (cell-edit range text)))
    (when (and (draft-new? e) (adds-rows? el) (< c (ncols el)) (not (string=? text "")))
      (run-callback! el 'on-row-add c text))
    (set-edit! el #f)))

(define (update-draft! el st)
  (define e (edit el))
  (set-edit! el (with-draft e st)))

(define (paste-draft! el)
  (define-values (row column) (let ([e (edit el)]) (values (draft-row e) (draft-column e))))
  (paste-clipboard! el (lambda (s)
                         (define e (edit el))
                         ;; only into the cell the paste was asked in
                         (when (and e (equal? (draft-row e) row) (equal? (draft-column e) column))
                           (update-draft! el (field-insert (draft-field e) s #:event 'paste #:line-breaks 'keep))))))

;; the font the cell editor draws in: the 'editor part's, or the grid's
(define (editor-font el) (or (look-ref (element-look el 'editor) 'font) (look-ref (element-look el) 'font)))

;; ---- keys ---------------------------------------------------------------------------------------

(define (plain-char? e k)
  (and (char? k) (not (char-iso-control? k))
       (not (mod? e 'control)) (not (mod? e 'meta))))

(define (on-edit-key el e)
  (define k (key-event-key e))
  (define shift? (mod? e 'shift))
  (cond
    [(eq? k 'escape) (grid-view-cancel-edit! el) #t]
    [(and (eq? k 'enter) (shortcut? e)) (grid-view-commit! el #:all? #t) #t]
    [(and (eq? k 'enter) (mod? e 'alt))
     (update-draft! el (field-insert (draft-field (edit el)) "\n" #:line-breaks 'keep #:time (event-time e))) #t]
    [(eq? k 'enter) (grid-view-commit! el) (move! el (if shift? -1 1) 0) #t]
    [(eq? k 'tab) (grid-view-commit! el) (move! el 0 (if shift? -1 1)) #t]
    [else
     (define st (draft-field (edit el)))
     (define-values (moved side)
       (text-input-arrow st e (display-text (field-text st)) (editor-font el) (grid-state-affinity (state el))))
     (set-grid-state-affinity! (state el) (if moved side 'after))
     (define r (or moved (text-input-key st e)))
     (cond [(eq? r 'paste) (paste-draft! el) #t]
           [(eq? r #t) #t]
           [r (update-draft! el r) #t]
           ;; a shortcut the editor does not use: commit, then let the application have it
           [else (when (or (shortcut? e) (mod? e 'control) (mod? e 'meta)) (grid-view-commit! el)) #f])]))

;; An editing command from a menu: all of it for the cell being edited; else Select All, and the rest is the
;; application's, whose data it is.
(define (on-edit-command el e)
  (define edit* (event-type e))
  (cond
    [(grid-view-editing? el)
     (define r (text-input-edit (draft-field (edit el)) edit*))
     (cond [(eq? r 'paste) (paste-draft! el)]
           [(not (eq? r #t)) (update-draft! el r)])
     #t]
    [(eq? edit* 'select-all) (and (current el) (select-all! el))]
    [else #f]))
(define (select-all! el)
  (select! el (grid-selection 0 0 (last-row el) (sub1 (ncols el))) #:scroll-to 'active)
  #t)
;; The last row of the source's, or the line for a new one where there is none.
(define (last-row el) (max 0 (sub1 (data-rows el))))

(define (on-grid-key el e)
  (define k (key-event-key e))
  (define shift? (mod? e 'shift)) (define cmd? (shortcut? e))
  (define s (current el))
  (define (go! dr dc) (move! el dr dc #:extend? shift? #:edge? cmd?) #t)
  (cond
    [(not s) #f]
    [(and cmd? (eqv? k #\a)) (select-all! el)]
    [(eq? k 'up) (go! -1 0)]
    [(eq? k 'down) (go! 1 0)]
    [(eq? k 'left) (go! 0 -1)]
    [(eq? k 'right) (go! 0 1)]
    [(eq? k 'home)
     (if cmd? (go-to! el 0 0 #:extend? shift?) (go-to! el (grid-selection-end-row s) 0 #:extend? shift?)) #t]
    [(eq? k 'end)
     (if cmd?
         (go-to! el (last-row el) (sub1 (ncols el)) #:extend? shift?)
         (go-to! el (grid-selection-end-row s) (sub1 (ncols el)) #:extend? shift?))
     #t]
    [(eq? k 'page-down)
     (define n (grid-view-visible-rows el))
     (scroll-rows! el n)
     (move! el n 0 #:extend? shift?) #t]
    [(eq? k 'page-up)
     (define n (let-values ([(i _shift) (place el)]) (page-rows el i -1)))
     (scroll-rows! el (- n))
     (move! el (- n) 0 #:extend? shift?) #t]
    [(eq? k 'tab) (move! el 0 (if shift? -1 1)) #t]
    [(and (eq? k 'enter) (not cmd?) (not (mod? e 'control)) (not (mod? e 'meta))) (grid-view-begin-edit! el) #t]
    [(and (memq k '(delete backspace)) (not cmd?))
     (define f (property el 'on-clear))
     (when (and f (property el 'on-edit) (element-enabled? el) (not (new-row? el (grid-selection-row s)))) (perform f (selected-range el s)))
     (and f #t)]
    [(plain-char? e k)
     (and (grid-view-begin-edit! el (string k)) #t)]
    [else #f]))

;; Input methods: a composition starts an edit (replacing the cell's text, as typing does) and is
;; drawn in the editor; a commit is typed text.
(define (on-text el e)
  (define t (text-event-text e))
  (case (text-event-type e)
    [(compose)
     (cond
       [(string=? t "") (set-grid-state-composition! (state el) #f) (invalidate! el '(paint)) #t]
       [(or (grid-view-editing? el) (grid-view-begin-edit! el ""))
        (set-grid-state-composition! (state el) (vector t (text-event-start e) (text-event-length e)))
        (invalidate! el '(paint)) #t]
       [else #f])]
    [(commit)
     (set-grid-state-composition! (state el) #f)
     (cond
       [(string=? t "") (invalidate! el '(paint)) #t]
       [(grid-view-editing? el)
        (update-draft! el (field-insert (draft-field (edit el)) t #:line-breaks 'keep #:time (event-time e))) #t]
       [else (and (grid-view-begin-edit! el t) #t)])]
    [else #f]))

;; ---- the pointer --------------------------------------------------------------------------------

(define (set-column-width! el c w)
  (define w* (max min-column (exact-round w)))
  (unless (= w* (col-w el c))
    (set-uncontrolled! el 'column-widths (hash-set (property el 'column-widths) c w*))
    (invalidate! el '(paint accessibility))
    (define f (property el 'on-column-resize))
    (when f (perform f c w*))))

;; What the program makes of it, its #:row-height gives: the grid keeps no height of a row.
(define (set-row-height! el r h)
  (define h* (max min-row (exact-round h)))
  (unless (or (new-row? el r) (>= r (data-rows el)) (= h* ((height-of el) r)))
    (run-callback! el 'on-row-resize r h*)
    ;; the same procedure may give another height now
    (set-grid-state-bars! (state el) #f)
    (invalidate! el '(measure paint accessibility))))

;; The width that shows the widest text of column c among the rows in view and its heading.
(define (fit-width el c)
  (define font (look-ref (element-look el) 'font))
  (define bold (look-ref (element-look el 'header) 'font font))
  (define (w-of s f) (let-values ([(w h) (text-size (display-text s) f)]) w))
  (define (cell-w r)
    (define st (style-at el r c))
    (define m (merge-shown-at el r c))
    (define t (grid-view-text-at el r c))
    (cond [(and m (< (grid-range-left m) (grid-range-right m))) 0]           ; over several columns: no one of them is for it
          [(not st) (w-of t (if (eq? (kind-at el r c) 'header) bold font))]
          [(cell-style-wrap? st) (min (w-of t (cell-font el r c st)) (- (col-w el c) (* 2 pad) 2))]
          [else (w-of t (cell-font el r c st))]))
  (exact-ceiling
   (+ (* 2 pad) 2
      (for/fold ([m (w-of (grid-source-column-label (src el) c) font)]) ([r (in-list (shown-rows el))])
        (max m (cell-w r))))))

(define (on-pointer-down el e)
  (define x (view-x-of el e)) (define y (event-y e))
  (define cells-held?
    (and (eq? (pointer-event-button e) 'left) (= (pointer-event-clicks e) 1) (not (mod? e 'shift)) (hold-cells! el e x y)))
  (define held? (and (eq? (pointer-event-button e) 'left) (= (pointer-event-clicks e) 1) (not (mod? e 'shift)) (on-draft-selection? el x y)))
  (release-selection! el)
  (unless (or held? cells-held?) (claim-press! el))
  (cond [cells-held? #t]
        [held? (hold-selection! el) #t]
        [(on-bar? el x y) (when (eq? (pointer-event-button e) 'left) (bar-press! el x y)) #t]
        [else (on-cell-pointer-down el e x y)]))
(define (on-cell-pointer-down el e x y)
  (define shift? (mod? e 'shift))
  (define-values (what r c) (hit el x y))
  (define edge (and (< y (heading-h el)) (edge-at el x)))
  (define row-edge (row-edge-at el x y))
  (define in-editor? (and (eq? (pointer-event-button e) 'left) (on-editor? el x y)))
  (when (and (grid-view-editing? el) (not edge) (not row-edge) (not in-editor?)) (grid-view-commit! el))
  (define s (current el))
  (define last-r (last-row el)) (define last-c (sub1 (ncols el)))
  (cond
    [edge (set-grid-state-drag! (state el) (vector 'resize edge x (col-w el edge)))]
    [row-edge (when (eq? (pointer-event-button e) 'left)
                (set-grid-state-drag! (state el) (vector 'resize-row row-edge y ((height-of el) row-edge))))]
    [in-editor? (press-editor! el x (pointer-event-clicks e) shift?)]
    [(not s) (void)]
    [(eq? what 'cell)
     (select! el (if shift? (grid-selection (grid-selection-row s) (grid-selection-column s) r c) (cell-selection r c)))
     (set-grid-state-drag! (state el) (vector 'cells))]
    ;; the menu is for all the columns that are selected
    [(and (eq? what 'column-heading) (eq? (pointer-event-button e) 'right) (whole-columns? el c)) (void)]
    [(eq? what 'column-heading)
     (select! el (if shift?
                     (grid-selection 0 (grid-selection-column s) last-r c)
                     (grid-selection 0 c last-r c))
              #:scroll-to 'active)
     (set-grid-state-drag! (state el) (vector 'columns))]
    [(eq? what 'row-heading)
     (select! el (if shift?
                     (grid-selection (grid-selection-row s) 0 r last-c)
                     (grid-selection r 0 r last-c))
              #:scroll-to 'active)
     (set-grid-state-drag! (state el) (vector 'rows))]
    [(eq? what 'corner) (select! el (grid-selection 0 0 last-r last-c) #:scroll-to 'active)])
  #t)

(define (on-pointer-move el e)
  (define d (grid-state-drag (state el)))
  (cond
    [(and (has-state? el 'pressed)
          (or (scroll-bar-move! el (down-bar el) (- (event-y e) (body-top el)))
              (scroll-bar-move! el (across-bar el) (- (view-x-of el e) (gutter-w el)))))
     #t]
    [(and d (has-state? el 'pressed))
     (define x (view-x-of el e)) (define y (event-y e))
     (case (vector-ref d 0)
       [(text) (drag-editor! el x (vector-ref d 1))]
       [(resize) (set-column-width! el (vector-ref d 1) (+ (vector-ref d 3) (- x (vector-ref d 2))))]
       [(resize-row) (set-row-height! el (vector-ref d 1) (+ (vector-ref d 3) (- y (vector-ref d 2))))]
       [else
        (define s (current el))
        (define-values (what r c) (hit el (max (gutter-w el) x) (max (body-top el) y) #:clamp? #t))
        (when (and s r c)
          (define sel
            (case (vector-ref d 0)
              [(cells) (grid-selection (grid-selection-row s) (grid-selection-column s) r c)]
              [(columns) (grid-selection 0 (grid-selection-column s) (last-row el) c)]
              [(rows) (grid-selection (grid-selection-row s) 0 r (sub1 (ncols el)))]))
          (select! el sel))])
     #t]
    [else #f]))

(define (on-click el e)
  (define x (view-x-of el e)) (define y (event-y e))
  (cond
    [(not (= (pointer-event-clicks e) 2)) #t]
    [(on-bar? el x y) #t]                         ; two quick presses on a bar are two pages, not an edit
    [(and (< y (heading-h el)) (edge-at el x)) => (lambda (c) (set-column-width! el c (fit-width el c)) #t)]
    [(row-edge-at el x y) => (lambda (r) (set-row-height! el r (content-height el r)) #t)]
    [else
     (define-values (what r c) (hit el x y))
     (when (eq? what 'cell) (grid-view-begin-edit! el))
     #t]))

(define (on-event el e)
  (case (event-type e)
    [(key-down)
     (and (element-enabled? el)
          (or (if (grid-view-editing? el) (on-edit-key el e) (on-grid-key el e))
              ;; a key the grid does not use: the application's (its keymap, its menus' shortcuts)
              (let ([f (property el 'on-key)]) (and f (perform #:default #f f e) #t))))]
    [(compose commit) (and (element-enabled? el) (on-text el e))]
    [(copy cut paste select-all undo redo) (and (element-enabled? el) (on-edit-command el e))]
    [(pointer-down) (on-pointer-down el e)]
    [(pointer-move) (on-pointer-move el e)]
    [(pointer-up) (let ([held (let-cells-go! el)])
                    ;; it moved nothing: the press it was
                    (when held (on-cell-pointer-down el (car held) (view-x-of el (car held)) (event-y (car held)))))
                  (when (release-selection! el) (press-editor! el (view-x-of el e) 1 #f))
                  (set-grid-state-drag! (state el) #f) (when (scroll-bar-release! el) (invalidate! el '(paint))) #t]
    [(click) (on-click el e)]
    [(context-menu) (heading-menu! el e)]
    [(wheel)
     (scroll-by-y! el (* wheel-step (wheel-event-dy e)))
     (scroll-to-x! el (+ (scroll-x el) (* wheel-step (wheel-event-dx e))))
     #t]
    ;; a draft whose text is on its way elsewhere waits for the end of that: line-of
    [(blur) (unless (dragged-out? el) (grid-view-commit! el)) (invalidate! el '(paint)) #f]
    [(focus) (invalidate! el '(paint)) #f]
    [else #f]))

;; ---- dragging cells, and dropping among them (rally #278) ----------------------------------------
;;
;;   #:drag-cells (what range -> drag or #f)   what the selection drags. A press that moves selects a range, so a drag
;;       begins where one would not: on the edge of the selected range (what is 'cells), or on the heading of rows or
;;       columns that are selected whole ('rows, 'columns). Asked at the press; one let go without moving is a click.
;;   #:drop-cells (grid-drop #:over (e place -> 'move, 'copy or #f) #:on-drop (e action place -> any))
;;       place: '(cell r c), '(before-row r) or '(before-column c), where r and c may be one past the last. Over the
;;       cells the cell is asked first, then the nearer line between two rows, then between two columns; over the
;;       headings and past the last row or column only the lines. A range of the grid's own, dragged by its edge, keeps
;;       its place under the pointer: the cell is where its first cell would go.
;; Like #:on-edit, on-drop changes the application's data; the grid moves nothing itself.
;; With #:on-column-move, columns that are selected whole are dragged by a heading to between two others, with neither of
;; these: where #:drag-cells has no drag of its own for them. Such a drag's value is a moving-columns, which only its grid takes.

(struct grid-drop (over on-drop))
(define (make-grid-drop #:over over #:on-drop on-drop) (grid-drop over on-drop))

;; What a press at (x, y) of the view would drag: 'cells, 'rows, 'columns or #f.
(define (held-at el x y)
  (define s (and (or (property el 'drag-cells) (property el 'on-column-move)) (element-enabled? el) (not (grid-view-editing? el)) (not (on-bar? el x y))
                 (grid-view-selection el)))
  (define range (and s (selected-range el s)))
  (define-values (what r c) (if range (hit el x y) (values #f #f #f)))
  (define-values (top left bottom right)
    (if range
        (values (grid-range-top range) (grid-range-left range) (grid-range-bottom range) (grid-range-right range))
        (values 0 0 0 0)))
  (define cells? (property el 'drag-cells))
  (case what
    [(row-heading) (and cells? (not (row-edge-at el x y)) (<= top r bottom) (= left 0) (= right (sub1 (ncols el))) 'rows)]
    [(column-heading) (and (whole-columns? el c) (not (edge-at el x)) 'columns)]
    [(cell)
     (define cr (cell-rect el r c))
     (define m (or (merged el r c) (grid-range r c r c)))
     ;; whether the indexes i to j, whose near and far sides are at `at` and at + size, have the pointer p on a side of from ... to
     (define (on-side? p at size i j from to)
       (or (and (<= (- p at) edge-grab) (or (= i from) (= i (add1 to))))
           (and (<= (- (+ at size) p) edge-grab) (or (= j to) (= j (sub1 from))))))
     (and cr cells?
          (or (and (<= top r bottom) (on-side? x (rect-x cr) (rect-w cr) (grid-range-left m) (grid-range-right m) left right))
              (and (<= left c right) (on-side? y (rect-y cr) (rect-h cr) (grid-range-top m) (grid-range-bottom m) top bottom)))
          'cells)]
    [else #f]))

;; Whether column c is selected whole.
(define (whole-columns? el c)
  (define s (grid-view-selection el))
  (define range (and s (positive? (data-rows el)) (selected-range el s)))
  (and range (<= (grid-range-left range) c (grid-range-right range)) (= (grid-range-top range) 0) (= (grid-range-bottom range) (last-row el))))

(struct moving-columns (grid first last))
(define (own-column-drag el range)
  (drag (drag-data #:value (moving-columns el (grid-range-left range) (grid-range-right range))) #:actions '(move) #:within-window? #t))
(define (moving-here el e)
  (define v (drag-data-value (drop-event-data e)))
  (and (moving-columns? v) (eq? (moving-columns-grid v) el) (property el 'on-column-move) v))
;; Before which column a drop at e puts them, or #f where they would stay as they are.
(define (column-place el v e)
  (define place (assq 'before-column (drop-places el e (- (drop-event-x e) (view-x el)) (drop-event-y e))))
  (and place (not (<= (moving-columns-first v) (cadr place) (add1 (moving-columns-last v)))) (cadr place)))
;; The application moves them, unless it answers #f; the widths and the selection, where they are the grid's own, follow.
(define (move-columns! el v before)
  (define-values (from to) (values (moving-columns-first v) (moving-columns-last v)))
  (define n (add1 (- to from)))
  (define at (if (> before to) (- before n) before))
  (define (goes-to c)
    (cond [(<= from c to) (+ at (- c from))]
          [(and (> c to) (< c before)) (- c n)]
          [(and (>= c before) (< c from)) (+ c n)]
          [else c]))
  (when (perform #:default #f (property el 'on-column-move) from to before)
    (set-uncontrolled! el 'column-widths (for/hash ([(c w) (in-hash (property el 'column-widths))]) (values (goes-to c) w)))
    (select! el (grid-selection 0 at (last-row el) (+ at n -1)) #:scroll-to 'active)
    (invalidate! el '(measure paint accessibility))))

(define (hold-cells! el e x y)
  (set-grid-state-cells-held! (state el) #f)
  (define what (held-at el x y))
  (define range (and what (grid-view-selected-range el)))
  (define f (property el 'drag-cells))
  (define d (and what (or (and f (perform #:default #f f what range))
                          (and (eq? what 'columns) (property el 'on-column-move) (own-column-drag el range)))))
  (and d (set-grid-state-cells-held! (state el) (cons e d)) #t))
(define (let-cells-go! el)
  (begin0 (grid-state-cells-held (state el)) (set-grid-state-cells-held! (state el) #f)))

;; The element's #:drag: the held press moved.
(define (drag-cells el x y)
  (define held (let-cells-go! el))
  (define range (and held (grid-view-selected-range el)))
  (when range
    (define-values (what r c) (hit el x y #:clamp? #t))
    (define (within i from to) (if (exact-integer? i) (- (max from (min i to)) from) 0))
    (set-grid-state-cells-out! (state el)
               (range-out (drag-dragged (cdr held))
                       (within r (grid-range-top range) (grid-range-bottom range))
                       (within c (grid-range-left range) (grid-range-right range))
                       (add1 (- (grid-range-bottom range) (grid-range-top range)))
                       (add1 (- (grid-range-right range) (grid-range-left range))))))
  (and held (cdr held)))
;; The range of this grid's own that e drags, or #f.
(define (own-cells el e)
  (define out (grid-state-cells-out (state el)))
  (and out (eq? (range-out-data out) (drop-event-data e)) out))

;; The places to ask about for a drop at (x, y) of the view, the likeliest first.
(define (drop-places el e x y)
  (define-values (what r c) (hit el x y #:clamp? #t))
  (define-values (inside _r _c) (hit el x y))
  (define (row-line) (min (data-rows el) (if (> y (+ (row-top el r) (/ ((height-of el) r) 2))) (add1 r) r)))
  (define (column-line) (if (> x (+ (column-left el c) (/ (col-w el c) 2))) (add1 c) c))
  (define (cell)
    (define out (own-cells el e))
    (define (placed i down count all) (max 0 (min (- i down) (- all count))))
    (if out
        (list 'cell (placed r (range-out-down out) (range-out-rows out) (data-rows el)) (placed c (range-out-across out) (range-out-columns out) (ncols el)))
        (let ([m (merged el r c)]) (if m (list 'cell (grid-range-top m) (grid-range-left m)) (list 'cell r c)))))
  (cond
    [(on-bar? el x y) '()]
    [(zero? (nrows el)) '((before-row 0))]
    [(zero? (ncols el)) '((before-column 0))]
    [else
     (case what
       [(row-heading) (list (list 'before-row (row-line)))]
       [(column-heading) (list (list 'before-column (column-line)))]
       [(cell) (append (if (and inside (not (new-row? el r))) (list (cell)) '()) (list (list 'before-row (row-line)) (list 'before-column (column-line))))]
       [else '()])]))
;; Where a row and a column begin, in view or not.
(define (row-top el r)
  (define f (frozen el))
  (cond
    [(row-shown el r) => placed-row-y]
    [(< r f) (+ (heading-h el) (heights el 0 r))]
    [else (row-line el r)]))
;; Where row r begins among the rows that scroll, in view or not. At most `far` rows out of view are asked their height, those
;; nearest to it; the rest count as usual ones, so a line far from the view is about there.
(define far 200)
(define (row-line el r)
  (define-values (i shift) (place el))
  (define from (- (body-top el) (exact-round shift)))
  (define top (+ (frozen el) i))
  (define last-exact (+ top far (length (rows-shown el))))
  (define first-exact (- top far))
  (cond [(or (not (property el 'row-height)) (real? (property el 'row-height))) (+ from (* (- r top) (row-h el)))]
        [(< r first-exact) (- from (heights el first-exact top) (* (- first-exact r) (row-h el)))]
        [(< r top) (- from (heights el r top))]
        [(> r last-exact) (+ from (heights el top last-exact) (* (- r last-exact) (row-h el)))]
        [else (+ from (heights el top r))]))
(define (column-left el c) (- (+ (gutter-w el) (columns-before el c)) (scroll-x el)))

;; Where a drop at e would go and how: (values place action), both #f when it is not taken.
(define (cells-drop-at el e)
  (define over (grid-drop-over (property el 'drop-cells)))
  (define taken
    (for/or ([place (in-list (drop-places el e (- (drop-event-x e) (view-x el)) (drop-event-y e)))])
      (define action (perform #:default #f over e place))
      (and action (cons place action))))
  (if taken (values (car taken) (cdr taken)) (values #f #f)))
(define (set-cells-drop! el place)
  (unless (equal? place (grid-state-cells-drop (state el)))
    (if place (set-grid-state-cells-drop! (state el) place) (set-grid-state-cells-drop! (state el) #f))
    (invalidate! el '(paint))))
(define (cells-drop-of el)
  (define d (property el 'drop-cells))
  (define moves? (property el 'on-column-move))
  (define (over! e)
    (define v (and moves? (moving-here el e)))
    (cond [v (define before (column-place el v e))
             (set-cells-drop! el (and before (list 'before-column before)))
             (and before 'move)]
          [d (over-cells! e)]
          [else #f]))
  (define (over-cells! e)
    (define-values (place action) (cells-drop-at el e))
    ;; the mark of a range of the grid's own is as large as the range
    (define out (own-cells el e))
    (set-cells-drop! el (and place (if (and out (eq? (car place) 'cell)) (append place (list (range-out-rows out) (range-out-columns out))) place)))
    action)
  (and (or d moves?)
       (drop-target #:over over!
                    #:on-leave (lambda () (set-cells-drop! el #f))
                    #:on-drop (lambda (e action)
                                (define v (and moves? (moving-here el e)))
                                (set-cells-drop! el #f)
                                (cond [v (define before (column-place el v e))
                                         (when before (move-columns! el v before))]
                                      [d (define-values (place asked) (cells-drop-at el e))
                                         (when place (perform (grid-drop-on-drop d) e action place))])))))

;; ---- a heading's menu (rally #107) --------------------------------------------------------------
;; A right press on a heading, or the Menu key or Shift-F10 while a column is selected whole, opens what #:column-menu gives
;; for the column. Elsewhere, and where that is #f, the grid's own #:context-menu does as for any element.
(define (heading-menu! el e)
  (define x (view-x-of el e)) (define y (event-y e))
  (define s (grid-view-selection el))
  (define-values (what r c) (hit el x y))
  (cond
    [(not (property el 'column-menu)) #f]
    ;; from the keyboard the place is under the element (root.rkt)
    [(>= y (full-h el))
     (define on (and s (grid-selection-column s)))
     (and on (whole-columns? el on) (open-column-menu! el on))]
    [(and (eq? what 'column-heading) (not (on-bar? el x y))) (open-column-menu! el c (rect (event-x e) y 0 0))]
    [else #f]))
;; at: where, in the grid's coordinates; else under the heading.
(define (open-column-menu! el c [at #f])
  (define r (element-root-of el))
  (define given (and r (perform #:default #f (property el 'column-menu) c)))
  (define m (if (pair? given) ((menu-service-make (root-menus r)) given) (and (element? given) given)))
  (define b (element-absolute-bounds el))
  (define left (max (gutter-w el) (min (view-w el) (column-left el c))))
  (and m
       (begin
         (root-open-overlay! r m #:anchor (rect-translate (or at (rect (+ (view-x el) left) (heading-h el) 0 0)) (rect-x b) (rect-y b))
                             #:placement 'pointer #:focus m #:from el)
         #t)))

;; The mark, over the cells and the headings: a frame round the cells, or a line between two rows or columns.
(define (paint-cells-drop el g w h)
  (define at (grid-state-cells-drop (state el)))
  (define color (and at (look-ref (element-look el) 'focus (look-ref (element-look el) 'foreground))))
  (define hh (heading-h el)) (define gw (gutter-w el))
  (when color
    (match at
      [(list 'cell r c sizes ...)
       (define m (merged el r c))
       (define-values (rows columns)
         (cond [(pair? sizes) (values (car sizes) (cadr sizes))]
               [m (values (add1 (- (grid-range-bottom m) (grid-range-top m))) (add1 (- (grid-range-right m) (grid-range-left m))))]
               [else (values 1 1)]))
       (define top (if (< r (frozen el)) hh (body-top el)))
       (define x (column-left el c)) (define y (row-top el r))
       (call-with-clip g gw top (max 0 (- w gw)) (max 0 (- h top))
         (lambda ()
           (stroke-rect! g color 2 (+ x 1) (+ y 1) (- (columns-before el (+ c columns)) (columns-before el c) 2)
                         (let ([end (min (nrows el) (+ r rows))])
                           (- (if (<= end (frozen el)) (heights el r end) (- (row-line el end) y)) 2)))))]
      [(list 'before-row r)
       (define y (- (if (zero? r) hh (+ (row-top el (sub1 r)) ((height-of el) (sub1 r)))) 1))
       (when (>= y (sub1 hh)) (fill-rect! g color 0 y w 2))]
      [(list 'before-column c)
       (define x (- (column-left el c) 1))
       (when (>= x (sub1 gw)) (fill-rect! g color x 0 2 h))])))

;; ---- painting -----------------------------------------------------------------------------------

(define display-text line-break-symbols)

(define (paint el g w h)
  (follow! el)
  (parameterize ([settled-bars (bars el)])
    (define bg (look-ref (element-look el) 'background))
    (when bg (fill-rect! g bg 0 0 w h))
    (call-with-clip g (view-x el) 0 (view-w el) h
      (lambda ()
        (parameterize ([settled-rows (rows-shown el)])
          (parameterize ([settled-merges (merges-shown el)])
            (call-with-translation g (view-x el) 0 (lambda () (paint-grid el g (view-w el) h)))))))
    (paint-bars el g w h)))
;; The cells and the headings, in the view's coordinates; w is its width.
(define (paint-grid el g w h)
  (define looks (looks-of el))
  (define sel (grid-view-selection el))
  (define range (and sel (selected-range el sel)))
  (define e (edit el))
  (paint-cells el g w h looks range e)
  (when (and sel (not e)) (paint-active-cell el g w h looks sel))
  (when e
    (define cr (editor-rect el e))
    (when cr (call-in-cells el g w h (draft-row e) (lambda () (paint-editor! el g cr e (hash-ref looks 'editor))))))
  (when (headings? el) (paint-headings el g w h looks range))
  (paint-cells-drop el g w h)
  (when (and (zero? (nrows el)) (property el 'empty))
    (define gw (gutter-w el))
    (paint-text g (property el 'empty) gw (heading-h el) (- w gw) (row-h el) (font-of looks) (heading-ink looks) 'start)))

;; The looks of the grid's parts, by name, 'look its own; and what follows from them.
(define (looks-of el)
  (for/hasheq ([part (in-list '(look gridline heading heading-selected header row-header section selected active editor))])
    (values part (if (eq? part 'look) (element-look el) (element-look el part)))))
(define (font-of looks) (look-ref (hash-ref looks 'look) 'font))
(define (ink-of looks) (look-ref (hash-ref looks 'look) 'foreground))
(define (line-of-cells looks) (look-ref (hash-ref looks 'gridline) 'border (look-ref (hash-ref looks 'look) 'border)))
(define (heading-ink looks) (look-ref (hash-ref looks 'heading) 'foreground (ink-of looks)))

;; t on one line in a box, as much of it as there is room for
(define (paint-text g t x y w h font ink align)
  (define shown (fit-text (display-text t) (max 0 (- w (* 2 pad))) font))
  (define-values (tw th) (text-size shown font))
  (define tx (case align
               [(end) (- (+ x w) pad tw)]
               [(center) (+ x (floor (/ (- w tw) 2)))]
               [else (+ x pad)]))
  (draw-label! g shown (floor tx) (+ y (floor (/ (- h th) 2))) font ink))
;; What scrolls is cut where it goes under what does not: the headings, and the frozen rows. draw draws a part of row r.
(define (call-in-cells el g w h r draw)
  (define gw (gutter-w el))
  (define frozen? (< r (frozen el)))
  (define y (if frozen? (heading-h el) (body-top el)))
  (call-with-clip g gw y (max 0 (- w gw)) (max 0 (- (if frozen? (body-top el) h) y)) draw))
(define (frozen-and-body el) (partition (lambda (p) (< (placed-row-index p) (frozen el))) (rows-shown el)))

;; The cells in view, and the line under the frozen rows.
(define (paint-cells el g w h looks range e)
  (define cols (shown-columns el))
  (define-values (frozen-rows body-rows) (frozen-and-body el))
  (define merges (merges-shown el))
  (define any? (positive? (hash-count merges)))
  (define (cell! r c x y cw rh) (paint-cell el g looks range e r c x y cw rh))
  (for ([rs (in-list (list body-rows frozen-rows))] #:when (pair? rs))
    (define first-row (placed-row-index (car rs)))
    (define drawn (make-hasheq))               ; the merged cells, each of which is drawn where the first of its cells is
    (call-in-cells el g w h first-row
      (lambda ()
        (for* ([placed (in-list rs)] [p (in-list cols)])
          (define r (placed-row-index placed)) (define c (car p))
          (define m (and any? (merge-of (hash-ref merges r '()) r c)))
          (cond
            [(not m) (cell! r c (cdr p) (placed-row-y placed) (col-w el c) (placed-row-height placed))]
            [(hash-ref drawn m #f) (void)]
            [else
             (hash-set! drawn m #t)
             (define b (merge-rect el m (< first-row (frozen el))))
             (cell! (grid-range-top m) (grid-range-left m) (rect-x b) (rect-y b) (rect-w b) (rect-h b))])))))
  (define line (line-of-cells looks))
  (when (and line (positive? (frozen el)))
    (define gw (gutter-w el))
    (fill-rect! g (look-ref (hash-ref looks 'heading) 'border line) gw (- (body-top el) 1) (- w gw) 1)))
;; (r, c) in its box, which for a merged one is all of it
(define (paint-cell el g looks range e r c x y cw rh)
  (define look (hash-ref looks 'look)) (define selected (hash-ref looks 'selected)) (define lines (hash-ref looks 'gridline))
  (define ink (ink-of looks))
  (define kind (kind-at el r c))
  (define kl (case kind [(header row-header section) (hash-ref looks kind)] [else #f]))
  (define in? (and range (grid-range-contains? range r c)))
  (define st (style-at el r c))
  (define fill (and st (cell-style-fill st)))
  (cond
    ;; a selected cell keeps its fill, under a tint of the selection
    [fill
     (fill-rect! g (cell-color el fill) x y cw rh)
     (define tint (and in? (look-ref selected 'background)))
     (cond [(or (string? tint) (rgba? tint)) (draw-look! g x y cw rh (hash-set selected 'background (color-with-alpha tint 0.5)) (fill-ground #f))]
           [tint (draw-look! g x y cw rh selected (fill-ground #f))])]          ; a gradient or a material
    [(or in? kl) (draw-look! g x y cw rh (if in? selected kl) (fill-ground #f))])
  (unless (and e (= r (draft-row e)) (= c (draft-column e)))
    (define plain-ink
      (cond [(and in? (not fill)) (look-ref selected 'foreground ink)] [kl (look-ref kl 'foreground ink)] [else ink]))
    (define font (font-of looks))
    (cond
      [st
       (define own (and (or fill (not in?)) (text-style-color (cell-style-text st))))
       (draw-styled! el g (grid-view-text-at el r c) x y cw rh (cell-font el r c st) (if own (cell-color el own) plain-ink) (align-at el r c) st)]
      [else (paint-text g (grid-view-text-at el r c) x y cw rh (look-ref (or kl look) 'font font) plain-ink (align-at el r c))])
    ;; the line for a new row says what it is, until it is typed in
    (when (and (zero? c) (new-row? el r) (not in?))
      (paint-text g (word 'new-row) x y cw rh font (heading-ink looks) 'start)))
  (define line (line-of-cells looks))
  (define (line! x y w h) (draw-look! g x y w h lines (lambda (g x y w h look) (when line (fill-rect! g line x y w h)))))
  (line! (+ x cw -1) y 1 rh)
  (line! x (+ y rh -1) cw 1))

;; The active cell's ring.
(define (paint-active-cell el g w h looks sel)
  (define look (hash-ref looks 'look)) (define active (hash-ref looks 'active))
  (define r (grid-selection-row sel)) (define c (grid-selection-column sel))
  (define m (merged el r c))
  ;; a cell that goes over the edge of the frozen rows has a part in each
  (define parts (if (and m (< r (frozen el)) (>= (grid-range-bottom m) (frozen el))) (list r (frozen el)) (list r)))
  (define ring (if (active? el) (look-ref look 'focus) (look-ref active 'border (look-ref look 'focus))))
  (define (draw-active! g x y w h look) (stroke-rect! g ring 2 (+ x 1) (+ y 1) (- w 2) (- h 2)))
  (for ([part (in-list parts)])
    (define cr (cell-rect el part c))
    (when cr
      (call-in-cells el g w h part
        (lambda () (draw-look! g (rect-x cr) (rect-y cr) (rect-w cr) (rect-h cr) active draw-active!))))))

;; The headings: letters across the top, numbers down the side, the corner.
(define (paint-headings el g w h looks range)
  (define heading (hash-ref looks 'heading)) (define heading-sel (hash-ref looks 'heading-selected))
  (define font (font-of looks))
  (define gw (gutter-w el)) (define hh (heading-h el)) (define top (body-top el))
  (define ink (heading-ink looks))
  (define line (look-ref heading 'border (line-of-cells looks)))
  (define (ink-if on?) (if on? (look-ref heading-sel 'foreground ink) ink))
  (draw-look! g 0 0 w hh heading (fill-ground #f))
  (draw-look! g 0 0 gw h heading (fill-ground #f))
  (define (paint-letters)
    (for ([p (in-list (shown-columns el))])
      (define c (car p)) (define x (cdr p)) (define cw (col-w el c))
      (define on? (and range (<= (grid-range-left range) c (grid-range-right range))))
      (when on? (draw-look! g x 0 cw hh heading-sel (fill-ground #f)))
      (paint-text g (grid-source-column-label (src el) c) x 0 cw hh font (ink-if on?) 'center)
      (when line (fill-rect! g line (+ x cw -1) 0 1 hh))))
  (define (paint-number placed)
    (define r (placed-row-index placed)) (define y (placed-row-y placed)) (define rh (placed-row-height placed))
    (define on? (and range (<= (grid-range-top range) r (grid-range-bottom range))))
    (when on? (draw-look! g 0 y gw rh heading-sel (fill-ground #f)))
    (paint-text g (grid-view-row-label el r) 0 y gw rh font (ink-if on?) 'end)
    (when line (fill-rect! g line 0 (+ y rh -1) gw 1)))
  (define-values (frozen-rows body-rows) (frozen-and-body el))
  (call-with-clip g gw 0 (max 0 (- w gw)) hh paint-letters)
  (call-with-clip g 0 top gw (max 0 (- h top)) (lambda () (for-each paint-number body-rows)))
  (for-each paint-number frozen-rows)
  (when line
    (fill-rect! g line 0 (- hh 1) w 1)
    (fill-rect! g line (- gw 1) 0 1 h)))
;; The bars, over the grid: a strip each in the headings' look, and the thumb; and the border around it all.
(define (paint-bars el g w h)
  (define look (element-look el))
  (define line (look-ref (element-look el 'gridline) 'border (look-ref look 'border)))
  (define strip (or (look-ref (element-look el 'heading) 'background) (look-ref look 'background)))
  (define thumb (or (look-ref look 'border) (look-ref look 'foreground)))
  (define vh (view-h el))
  ;; the strip down the side, and its edge towards the cells
  (define left (view-x el))
  (define side (if (> left 0) 0 (view-w el)))
  (when (bar-down? el)
    (when strip (fill-rect! g strip side 0 bar-size h))
    (when line (fill-rect! g line (if (> left 0) (sub1 left) side) 0 1 h))
    (define place ((scroll-bar-place (down-bar el))))
    (when place
      (draw-scroll-thumb! g el (+ side 3) (+ (body-top el) (car place) 2) 4 (max 0 (- (cdr place) 4)) thumb)))
  (when (bar-across? el)
    (when strip (fill-rect! g strip 0 vh w bar-size))
    (when line (fill-rect! g line 0 vh w 1))
    (define place ((scroll-bar-place (across-bar el))))
    (when place
      (draw-scroll-thumb! g el (+ left (gutter-w el) (car place) 2) (+ vh 3) (max 0 (- (cdr place) 4)) 4 thumb)))
  (when (look-ref look 'border)
    (stroke-rect! g (look-ref look 'border) 1 0.5 0.5 (- w 1) (- h 1))))

;; Whether typing goes to the grid.
(define (active? el) (and (has-state? el 'focused) (element-enabled? el)))

;; The box of the cell being edited, no taller than the part of the view it is in, so that its line can be seen; or #f.
(define (editor-rect el e)
  (define r (draft-row e))
  (define cr (cell-rect el r (draft-column e)))
  (define room (if (< r (frozen el)) (- (body-top el) (heading-h el)) (- (view-h el) (body-top el))))
  (and cr (struct-copy rect cr [h (min (rect-h cr) (max (row-h el) room))])))
;; The pointer in the editor. Its place, its text and how far that is scrolled are those that paint-editor! drew.
(define (on-editor? el x y)
  (define e (edit el))
  (define cr (and e (editor-rect el e)))
  (and cr (rect-contains? (struct-copy rect cr [w (editor-width el (display-text (field-text (draft-field e))) (editor-font el) cr)]) x y)
       (>= x (gutter-w el)) (>= y (if (< (draft-row e) (frozen el)) (heading-h el) (body-top el)))))
;; proc: a procedure of text-input-press's arguments from the text as it is drawn to x
(define (in-editor el x proc)
  (define e (edit el))
  (define cr (editor-rect el e))
  (define s (display-text (field-text (draft-field e)))) (define font (editor-font el))
  (when cr
    (proc (draft-field e) s font (grid-state-edit-scroll (state el))
          (max 0 (- (editor-width el s font cr) (* 2 box-pad-x))) (- x (rect-x cr) box-pad-x))))
;; Whether (x, y) is on the draft's selection as it was last drawn.
(define (on-draft-selection? el x y)
  (and (element-enabled? el) (not (on-bar? el x y)) (on-editor? el x y) (grid-state-selection-drawn? (state el))
       (in-editor el x text-input-on-selection?)))
;; The draft, for dragging its text and dropping text on it: elements/text-drag.rkt.
(define (line-of el)
  (text-line (lambda () (let ([e (edit el)]) (and e (draft-field e))))
             (lambda (x) (in-editor el (- x (view-x el)) (lambda (st s font scroll w x) (text-input-hit s font scroll w x))))
             (lambda (st) (place-in-editor! el st 'before))
             (lambda () (grid-state-composition (state el)))
             'keep
             (lambda () (grid-view-commit! el))))
(define (drop-of el)
  (if (grid-view-editing? el)
      (text-line-drop el (line-of el) #:at? (lambda (x y) (let ([x (- x (view-x el))]) (and (not (on-bar? el x y)) (on-editor? el x y)))))
      (cells-drop-of el)))
(define (place-in-editor! el st side)
  (set-grid-state-affinity! (state el) side)
  (update-draft! el st))
(define (press-editor! el x clicks extend?)
  (in-editor el x
    (lambda (st s font scroll w x)
      (cond
        [extend? (drag-in! el st (list 1 0 0 #f) s font scroll w x)
                 (set-grid-state-drag! (state el) (vector 'text (list 1 0 0 #f)))]
        [else (define-values (new press side) (text-input-press st s font scroll w x clicks))
              (set-grid-state-drag! (state el) (vector 'text press))
              (place-in-editor! el new side)]))))
(define (drag-editor! el x press)
  (when (grid-view-editing? el) (in-editor el x (lambda (st s font scroll w x) (drag-in! el st press s font scroll w x)))))
(define (drag-in! el st press s font scroll w x)
  (define-values (new side) (text-input-drag st press s font scroll w x))
  (place-in-editor! el new side))

;; As wide as its text needs, up to the view's edge.
(define (editor-width el s font cr)
  (define-values (tw th) (text-size s font))
  (max 0 (min (max (rect-w cr) (+ (exact-ceiling tw) (* 2 box-pad-x) 2)) (- (view-w el) (rect-x cr)))))
;; The editor: a text box over the cell, in the editor part's look over the grid's, its box as tall as the cell.
(define (paint-editor! el g cr e editor-part)
  (define editor (for/fold ([m (element-look el)]) ([(k v) (in-hash editor-part)] #:when v) (hash-set m k v)))
  (define box (hash-set editor 'control-height (rect-h cr)))
  (define st (draft-field e))
  (define font (look-ref editor 'font))
  (define comp (grid-state-composition (state el)))
  (define-values (from to) (field-range st))
  (define text (field-text st))
  (define-values (shown caret a b marked)
    (if comp
        (let* ([t (vector-ref comp 0)] [s* (string-append (substring text 0 from) t (substring text to))]
               [caret (+ from (min (vector-ref comp 1) (string-length t)))])
          (values s* caret caret caret (cons from (+ from (string-length t)))))
        (values text (field-caret st) from to #f)))
  (define shown* (display-text shown))
  (define ew (editor-width el shown* font cr))
  (define affinity (if comp 'before (grid-state-affinity (state el))))
  (define scroll (text-input-scroll shown* font (grid-state-edit-scroll (state el)) caret (max 0 (- ew (* 2 box-pad-x))) affinity))
  (set-grid-state-edit-scroll! (state el) scroll)
  (define caret-rect
    (call-with-translation g (rect-x cr) (rect-y cr)
      (lambda ()
        (draw-text-input! g ew (rect-h cr) shown* scroll a b caret
                          box (element-look el 'editor-selection) box
                          #:ring (ring-look el box) #:focused? (active? el) #:marked marked #:affinity affinity
                          #:drop-at (and (not comp) (drop-mark el))))))
  (set-grid-state-selection-drawn?! (state el) (and (active? el) (not comp) (< from to)))
  (hash-set! (element-data el) 'caret-rect
             (rect (+ (view-x el) (rect-x cr) (rect-x caret-rect)) (+ (rect-y cr) (rect-y caret-rect))
                   (rect-w caret-rect) (rect-h caret-rect))))

;; ---- size ---------------------------------------------------------------------------------------

(define (intrinsic el)
  (follow! el)
  (define cols (min 5 (ncols el)))
  (size (+ (gutter-w el) (for/sum ([c (in-range cols)]) (col-w el c)) 1)
        (let ([n (min 10 (nrows el))]) (+ (heading-h el) (heights el 0 n) (* (row-h el) (max 0 (- 3 n))) 1))))

;; Selects the cell or row a key names, as a click would, and brings it into view; #f when there is
;; none. A key is what the cell's or row's node has: '(cell r c) or '(row r).
(define (grid-view-select! el key)
  (match key
    [(list 'cell (? (below nrows el) r) (? (below ncols el) c)) (select! el (cell-selection r c)) #t]
    [(list 'row (? (below nrows el) r))
     #:when (positive? (ncols el))
     (select! el (grid-selection r 0 r (sub1 (ncols el))) #:scroll-to 'active) #t]
    [_ #f]))
(define ((below count el) v) (and (exact-nonnegative-integer? v) (< v (count el))))

;; A row's cells as text, a tab between them: how a table's row is copied.
(define (row-text el r)
  (define merges (row-merges el r))
  (define (text c)
    (define m (merge-of merges r c))
    (if (and m (not (and (= r (grid-range-top m)) (= c (grid-range-left m))))) "" (grid-view-text-at el r c)))
  (string-join (for/list ([c (in-range (ncols el))]) (text c)) "\t"))

;; ---- accessibility ------------------------------------------------------------------------------

(define (a11y-rows el)
  (define s (src el))
  (define sel (grid-view-selection el))
  (define range (and sel (selected-range el sel)))
  (define left (view-x el))
  (define cols (for/list ([p (in-list (shown-columns el))]) (cons (car p) (+ left (cdr p)))))
  (define gw (gutter-w el)) (define w (view-w el))
  (define merges (merges-shown el))
  (define told (make-hasheq))                 ; a merged cell is one node, in the first row in view that has a part of it
  (define (cell-nodes placed)
    (define r (placed-row-index placed))
    (for*/list ([p (in-list cols)]
                [m (in-value (merge-of (hash-ref merges r '()) r (car p)))]
                #:unless (and m (hash-ref told m #f)))
      (cond
        [m (hash-set! told m #t)
           (define b (merge-rect el m (< r (frozen el))))
           (cell-node (grid-range-top m) (grid-range-left m) (rect-translate b left 0)
                      (add1 (- (grid-range-bottom m) (grid-range-top m))) (add1 (- (grid-range-right m) (grid-range-left m))))]
        [else (cell-node r (car p) (rect (cdr p) (placed-row-y placed) (col-w el (car p)) (placed-row-height placed)) #f #f)])))
  (define (cell-node r c bounds row-span column-span)
    (define key (list 'cell r c))
    (define t (grid-view-text-at el r c))
    (define kind (kind-at el r c))
    (define new? (new-row? el r))
    (vnode key (if (eq? kind 'header) 'column-header (if (eq? kind 'row-header) 'row-header 'cell))
           t #:value t
           #:bounds bounds #:row-span row-span #:column-span column-span
           #:states (append (if (and range (grid-range-contains? range r c)) '(selected) '())
                            (if (and (not new?) (grid-source-loading? s r c)) '(busy) '()))
           #:row-index r #:column-index c
           #:presents (and (not new?) (grid-source-presents s r c)) #:text (lambda () (grid-view-text-at el r c))
           #:actions (let ([a (hasheq 'select (lambda (arg) (when (and (< r (nrows el)) (< c (ncols el))) (select! el (cell-selection r c)))))])
                       (if (editable-at? el r c)
                           (hash-set a 'set-value
                                     (lambda (v)
                                       (define f (property el 'on-edit))
                                       (cond
                                         [new? (when (and (string? v) (not (string=? v ""))) (run-callback! el 'on-row-add c v))]
                                         [(and f (string? v) (not (covered? el r c))) (perform f (cell-edit (grid-range r c r c) v))])))
                           a))))
  (append
   (if (headings? el)
       (list (vnode '(headings) 'row #f #:bounds (rect left 0 w (heading-h el))
                    #:children (for/list ([p (in-list cols)])
                                 (vnode (list 'heading (car p)) 'column-header (grid-source-column-label s (car p))
                                        #:bounds (rect (cdr p) 0 (col-w el (car p)) (heading-h el))
                                        #:column-index (car p)
                                        #:actions (if (property el 'column-menu)
                                                      (hasheq 'show-menu (lambda (arg) (when (< (car p) (ncols el)) (open-column-menu! el (car p)))))
                                                      (hasheq))))))
       '())
   (for/list ([placed (in-list (rows-shown el))])
     (define r (placed-row-index placed)) (define y (placed-row-y placed)) (define rh (placed-row-height placed))
     (vnode (list 'row r) 'row (row-name el r) #:bounds (rect left y w rh) #:row-index r
            #:text (lambda () (row-text el r))
            #:states (if (and range (<= (grid-range-left range) 0) (>= (grid-range-right range) (sub1 (ncols el)))
                              (<= (grid-range-top range) r (grid-range-bottom range)))
                         '(selected) '())
            #:children (append
                        (if (headings? el)
                            (list (vnode (list 'row-label r) 'row-header (row-name el r)
                                         #:bounds (rect left y gw rh) #:row-index r))
                            '())
                        (cell-nodes placed))))))

(define-element grid-view
  #:style-names (#:parts (gridline heading heading-selected header row-header section selected active editor editor-selection scroll-bar))
  #:keeps '(kept)
  #:properties (append look-properties
                  (properties [source (vector-grid-source '()) measure paint accessibility #:contract grid-source?]
                              [selection #f paint accessibility #:contract (or/c #f grid-selection?)]
                              [frozen-rows 0 paint accessibility #:contract exact-nonnegative-integer?]
                              [headings? #t measure paint accessibility #:contract boolean?]
                              [row-height #f measure paint accessibility #:contract (or/c #f (>/c 0) 'content (procedure-arity-includes/c 1))]
                              [on-row-resize #f #:contract (or/c #f (takes/c (-> index/c (>/c 0) any)))]
                              [column-width 100 measure paint accessibility #:contract (>/c 0)]
                              [column-widths (hash) measure paint accessibility
                                             #:contract (and/c immutable? (hash/c exact-nonnegative-integer? (>/c 0) #:flat? #t))]
                              [empty #f paint #:contract (or/c #f string?)]
                              [on-select #f #:contract (or/c #f (takes/c (-> grid-selection? any)))]
                              [on-edit #f #:contract (or/c #f (takes/c (-> cell-edit? any)))]
                              [on-clear #f #:contract (or/c #f (takes/c (-> grid-range? any)))]
                              [on-column-resize #f #:contract (or/c #f (takes/c (-> exact-nonnegative-integer? (>/c 0) any)))]
                              [on-column-move #f #:contract (or/c #f (takes/c (-> index/c index/c index/c any/c)))]
                              [column-menu #f accessibility #:contract (or/c #f (takes/c (-> index/c (or/c #f list? element?))))]
                              [on-row-add #f measure paint accessibility #:contract (or/c #f (takes/c (-> index/c string? any)))]
                              [on-scroll #f #:contract (or/c #f (takes/c (-> (or/c #f grid-range?) any)))]
                              [on-draft #f #:contract (or/c #f (takes/c (-> (or/c #f string?) any)))]
                              [on-key #f #:contract (or/c #f (takes/c (-> key-event? any/c)))]
                              [drag-cells #f #:contract (or/c #f (takes/c (-> (or/c 'cells 'rows 'columns) grid-range? (or/c #f drag?))))]
                              [drop-cells #f #:contract (or/c #f grid-drop?)]))
  #:content 'source
  #:intrinsic intrinsic
  #:layout lay-out
  #:paint paint
  #:pans (lambda (el) '(x y))
  #:on-event on-event
  #:drag (lambda (el x y) (or (drag-selection el (line-of el)) (drag-cells el (- x (view-x el)) y)))
  #:drop drop-of
  #:cursor (lambda (el x y)
             (define d (and (has-state? el 'pressed) (grid-state-drag (state el))))
             (cond [d (case (vector-ref d 0) [(resize) 'col-resize] [(resize-row) 'row-resize] [(text) 'text] [else 'default])]
                   [(selection-held? el) 'default]
                   [(row-edge-at el (- x (view-x el)) y) 'row-resize]
                   [(held-at el (- x (view-x el)) y) 'grab]
                   [(and (not (on-bar? el x y)) (on-editor? el (- x (view-x el)) y))
                    (if (on-draft-selection? el (- x (view-x el)) y) 'default 'text)]
                   [(and (< y (heading-h el)) (not (on-bar? el x y)) (edge-at el x)) 'col-resize]
                   [else 'default]))
  #:edits (lambda (el)
            (cond [(not (element-enabled? el)) (hasheq)]
                  [(grid-view-editing? el) (field-edits (draft-field (edit el)))]
                  [(current el) (hasheq 'select-all #t)]
                  [else (hasheq)]))
  #:focusable? #t
  #:repaint-boundary? #t   ; the first and last rows and columns may show in part
  #:role 'grid
  ;; 'select takes a key as the rows' nodes have them: '(cell r c), or '(row r) for the whole row
  #:semantics (lambda (el)
                (semantics #:role 'grid
                           #:states (if (or (property el 'on-edit) (property el 'on-row-add)) '(multiselectable) '(multiselectable read-only))
                           #:actions (hasheq 'select (lambda (key) (grid-view-select! el key)))
                           #:extras (list (cons 'row-count (nrows el)) (cons 'column-count (ncols el)))))
  #:rows a11y-rows
  #:active-row (lambda (el)
                 (define s (grid-view-selection el))
                 (and s (list 'cell (grid-selection-row s) (grid-selection-column s)))))
