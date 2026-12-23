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
         "../geom.rkt" "../gfx.rkt" "../private/element.rkt" "../semantics.rkt" "../action.rkt" "../root.rkt" "../input.rkt" "../private/paste.rkt" "../private/text-drag.rkt" "../drag.rkt"
         "../grid-source.rkt" (only-in "../signal.rkt" signal-observe! signal-peek) "../field-model.rkt" (only-in "../accessibility.rkt" vnode) "../private/scroll-bar.rkt" (only-in "../words.rkt" word) (only-in "../controls/menu.rkt" menu)
         (only-in "../look.rkt" text-size fit-text draw-label! box-pad-x)
         "../controls/base.rkt" (only-in "text-field.rkt" draw-text-input! text-input-edit text-input-key text-input-arrow text-input-scroll text-input-hit text-input-on-selection? text-input-press text-input-drag line-break-symbols))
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
          [grid-view-row-label (-> grid-view? index/c string?)]
          [grid-view-takes-text? (-> grid-view? index/c index/c boolean?)]
          [grid-view-visible-rows (-> grid-view? exact-positive-integer?)]
          [grid-view-column-width (-> grid-view? index/c (>/c 0))]
          [grid-view-cell-rect (-> grid-view? index/c index/c (or/c #f rect?))]))

(define pad 6)          ; a cell's text inset
(define edge-grab 4)    ; how near a heading's right edge the pointer resizes the column
(define min-column 16)

;; ---- the table and its geometry --------------------------------------------------------------------

(define (src el) (property el 'source))
;; While the grid is in a window, a change of its source's data (the source's revision, grid-source.rkt) asks for
;; a frame, which reads the cells in view again. Called where the source is read for a frame, so a new source
;; is followed in place of the old.
(define (follow! el)
  (define source (src el))
  (unless (eq? source (hash-ref (element-data el) 'followed #f))
    (hash-set! (element-data el) 'followed source)
    (define revision (grid-source-revision source))
    (define (seen!) (hash-set! (element-data el) 'seen-revision (and revision (signal-peek revision))))
    (define (heard _)
      (seen!)
      (invalidate! el '(measure paint accessibility)))
    (seen!)
    (link! el 'source
           (lambda ()
             ;; a grid that comes back into a window catches up with what changed while it was out
             (when (and revision (not (equal? (signal-peek revision) (hash-ref (element-data el) 'seen-revision #f))))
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
(define (kind-at el r c) (if (new-row? el r) 'plain (grid-source-cell-kind (src el) r c)))
(define (align-at el r c) (if (new-row? el r) 'start (grid-source-align (src el) r c)))
(define (grid-view-row-label el r) (if (new-row? el r) "+" (grid-source-row-label (src el) r)))
(define (row-name el r) (if (new-row? el r) (word 'new-row) (grid-source-row-label (src el) r)))
(define (grid-view-takes-text? el r c)
  (or (new-row? el r) (and (property el 'on-edit) (grid-source-editable? (src el) r c))))
(define (ncols el) (grid-source-columns (src el)))
(define (data el) (element-data el))
(define (row-h el) (or (property el 'row-height) (look-ref (element-look el) 'control-height 24)))
(define (headings? el) (property el 'headings?))
(define (heading-h el) (if (headings? el) (row-h el) 0))
(define (frozen el) (min (property el 'frozen-rows) (data-rows el)))
(define (body-top el) (+ (heading-h el) (* (frozen el) (row-h el))))
(define (full-w el) (rect-w (element-bounds el)))
(define (full-h el) (rect-h (element-bounds el)))

;; The scroll bars (rally #106) are strips along the right (under direction 'rtl the left) and bottom edges, there when the rows or the
;; columns do not all fit, and the cells have what is left: view-w by view-h. Whether each is needed turns
;; on the other, so it is settled in one place, and kept until something it reckons with changes.
(define bar-size 10)
(define (rows-fitting el h) (max 1 (quotient (exact-floor (max 0 (- h (body-top el)))) (row-h el))))
(define (all-columns-w el) (+ (gutter-w el) (columns-before el (ncols el))))
;; How wide the first n columns are.
(define (columns-before el n)
  (define w (property el 'column-width))
  (+ (* w n) (for/sum ([(c cw) (in-hash (property el 'column-widths))] #:when (< c n)) (- cw w))))
(define (bars el)
  (define W (full-w el)) (define H (full-h el))
  (define key (list W H (nrows el) (ncols el) (frozen el) (row-h el) (headings? el) (gutter-w el)
                    (property el 'column-width) (property el 'column-widths)))
  (define kept (hash-ref (data el) 'bars #f))
  (cond
    [(and kept (equal? (car kept) key)) (cdr kept)]
    [else
     (define rows (- (nrows el) (frozen el)))
     (define cols-w (all-columns-w el))
     (define (down? h) (> rows (rows-fitting el h)))
     (define (across? w) (> cols-w w))
     (define down0 (down? H))
     (define across0 (across? (if down0 (- W bar-size) W)))
     (define down (or down0 (and across0 (down? (- H bar-size)))))
     (define across (or across0 (and down (across? (- W bar-size)))))
     (define v (cons down across))
     (hash-set! (data el) 'bars (cons key v))
     v]))
;; A paint asks for the view's size for every row and column it draws: it settles the bars once.
(define settled-bars (make-parameter #f))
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

;; Where the grid is scrolled to: 'top and 'left are the first row and column in view, 'down and 'across how much of
;; each is out of it, in pixels and parts of one (a trackpad moves by less than a pixel at a time). Kept by row and
;; column, so that one resized before them leaves the view where it is. Read through scroll-y and scroll-x, which
;; are how far the rows below the frozen ones, and the columns, are scrolled, and keep to what there is to scroll now.
(define (grid-view-visible-rows el) (rows-fitting el (view-h el)))   ; how many below the frozen ones fit whole
(define (rows-room el) (max (row-h el) (- (view-h el) (body-top el))))
(define (columns-room el) (max 0 (- (view-w el) (gutter-w el))))
(define (most-y el) (max 0 (- (* (- (nrows el) (frozen el)) (row-h el)) (rows-room el))))
(define (most-x el) (max 0 (- (columns-before el (ncols el)) (columns-room el))))
(define (scroll-y el)
  (define rows (- (hash-ref (data el) 'top 0) (frozen el)))
  (max 0 (min (most-y el) (+ (* rows (row-h el)) (hash-ref (data el) 'down 0)))))
(define (scroll-x el)
  (define c (min (hash-ref (data el) 'left 0) (max 0 (sub1 (ncols el)))))
  (max 0 (min (most-x el) (+ (columns-before el c) (min (col-w el c) (hash-ref (data el) 'across 0))))))
;; What is drawn, and what the pointer is on, is at whole pixels: how far that is, and the first row or column there
;; with how much of it is out of the view.
(define (first-row el)
  (define y (exact-round (scroll-y el)))
  (define n (exact-floor (/ y (row-h el))))
  (values (+ (frozen el) n) (- y (* n (row-h el)))))
(define (first-column el [x (exact-round (scroll-x el))])
  ;; from the column kept as the first, which is the one unless the view reached the end of the columns
  (define from (min (hash-ref (data el) 'left 0) (max 0 (sub1 (ncols el)))))
  (let loop ([c from] [out (- x (columns-before el from))])
    (cond [(and (< out 0) (> c 0)) (loop (sub1 c) (+ out (col-w el (sub1 c))))]
          [(and (< c (sub1 (ncols el))) (>= out (col-w el c))) (loop (add1 c) (- out (col-w el c)))]
          [else (values c (max 0 out))])))
(define (grid-view-top el) (let-values ([(r out) (first-row el)]) r))
(define (grid-view-left el) (let-values ([(c out) (first-column el)]) c))

;; The rows drawn: the frozen ones, then from top while they start inside the view.
(define (shown-rows el)
  (define-values (top out) (first-row el)) (define h (view-h el)) (define rh (row-h el))
  (append (for/list ([r (in-range (frozen el))]) r)
          (for/list ([r (in-range top (nrows el))]
                     #:break (>= (+ (body-top el) (- out) (* (- r top) rh)) h))
            r)))
;; The columns drawn and their x: from left while they start inside the view.
(define (shown-columns el)
  (define w (view-w el))
  (define-values (left out) (first-column el))
  (let loop ([c left] [x (- (gutter-w el) out)] [acc '()])
    (if (or (>= c (ncols el)) (>= x w))
        (reverse acc)
        (loop (add1 c) (+ x (col-w el c)) (cons (cons c x) acc)))))

(define (row-y el r)
  (define-values (top out) (first-row el))
  (cond [(< r (frozen el)) (+ (heading-h el) (* r (row-h el)))]
        [(< r top) #f]
        [else (let ([y (+ (body-top el) (- out) (* (- r top) (row-h el)))]) (and (< y (view-h el)) y))]))
(define (column-x el c)
  (for/first ([p (in-list (shown-columns el))] #:when (= (car p) c)) (cdr p)))
(define (grid-view-cell-rect el r c)
  (define inside (cell-rect el r c))
  (and inside (rect-translate inside (view-x el) 0)))
(define (cell-rect el r c)
  (define y (and (< r (nrows el)) (row-y el r)))
  (define x (and y (column-x el c)))
  (and x (rect x y (col-w el c) (row-h el))))

;; What is at (x, y): (values what row column), what being 'cell, 'column-heading, 'row-heading,
;; 'corner or #f. With clamp?, a point past the cells gives the nearest (a drag that left the grid).
(define (hit el x y #:clamp? [clamp? #f])
  (define n (nrows el)) (define m (ncols el))
  (define rh (row-h el))
  (define-values (top down) (first-row el))
  (define-values (left across) (first-column el))
  (define r
    (cond [(< y (heading-h el)) 'heading]
          [(< y (body-top el)) (exact-floor (/ (- y (heading-h el)) rh))]
          [else (+ top (exact-floor (/ (+ down (- y (body-top el))) rh)))]))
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

;; The column whose heading's right edge is near x, or #f.
(define (edge-at el x)
  (for/first ([p (in-list (shown-columns el))]
              #:when (let ([edge (+ (cdr p) (col-w el (car p)))])
                       (and (> edge (gutter-w el)) (<= (abs (- x edge)) edge-grab))))
    (car p)))

;; ---- scrolling ---------------------------------------------------------------------------------------

(define (scroll-to-y! el y)
  (define before (exact-round (scroll-y el)))
  (define to (max 0 (min y (most-y el))))
  (define n (exact-floor (/ to (row-h el))))
  (hash-set! (data el) 'top (+ (frozen el) n))
  (hash-set! (data el) 'down (- to (* n (row-h el))))
  (unless (= before (exact-round (scroll-y el))) (invalidate! el '(paint accessibility))))
(define (scroll-to-x! el x)
  (define before (exact-round (scroll-x el)))
  (define to (max 0 (min x (most-x el))))
  (define-values (c out) (first-column el to))
  (hash-set! (data el) 'left c)
  (hash-set! (data el) 'across out)
  (unless (= before (exact-round (scroll-x el))) (invalidate! el '(paint accessibility))))
(define (scroll-rows! el n) (scroll-to-y! el (+ (scroll-y el) (* n (row-h el)))))

;; As little as shows the whole cell; one wider than the view shows its start.
(define (grid-view-scroll-to! el r c)
  ;; from start to start + extent, in a view of room at `at`: where the view goes, or #f
  (define (least at room start extent)
    (cond [(or (< start at) (> extent room)) (and (not (= start at)) start)]
          [(> (+ start extent) (+ at room)) (- (+ start extent) room)]
          [else #f]))
  (unless (< r (frozen el))
    (define y (least (scroll-y el) (rows-room el) (* (- r (frozen el)) (row-h el)) (row-h el)))
    (when y (scroll-to-y! el y)))
  (define x (least (scroll-x el) (columns-room el) (columns-before el c) (col-w el c)))
  (when x (scroll-to-x! el x)))

;; The bars. A page is what fits less a little of what was in view: a row down the side, a column's width along the bottom.
(define (part-of n of) (if (zero? of) 0 (/ n of)))
(define (down-bar el)
  (define (track) (- (view-h el) (body-top el)))
  (scroll-bar 'vertical track
              (lambda ()
                (and (bar-down? el)
                     (scroll-thumb (track) (rows-room el) (* (- (nrows el) (frozen el)) (row-h el))
                                   (or (scroll-bar-dragged el 'vertical) (part-of (exact-round (scroll-y el)) (most-y el))))))
              (lambda (f) (scroll-to-y! el (* f (most-y el))))
              (lambda (way) (scroll-rows! el (* way (max 1 (sub1 (grid-view-visible-rows el))))))))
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
;; s inside the table; the line for a new row is in no range but its own cell's.
(define (within el s0)
  (define s (grid-selection-clamp s0 (nrows el) (ncols el)))
  (define last-r (sub1 (data-rows el)))
  (define (new? r) (new-row? el r))
  (cond [(not s) #f]
        [(and (new? (grid-selection-row s)) (new? (grid-selection-end-row s))) (cell-selection (grid-selection-row s) (grid-selection-column s))]
        [(or (new? (grid-selection-row s)) (new? (grid-selection-end-row s)))
         (struct-copy grid-selection s [row (min last-r (grid-selection-row s))] [end-row (min last-r (grid-selection-end-row s))])]
        [else s]))
(define (current el)
  (or (grid-view-selection el)
      (and (positive? (nrows el)) (positive? (ncols el)) (cell-selection (frozen-or-0 el) 0))))
;; The cell typing would edit: the selection's active cell, or the first cell when there is none.
(define (grid-view-active-cell el)
  (define s (current el))
  (and s (cons (grid-selection-row s) (grid-selection-column s))))
(define (frozen-or-0 el) (if (< (frozen el) (nrows el)) (frozen el) 0))

(define (select! el s0 #:scroll-to [at 'end])
  (define s (or (within el s0) s0))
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
;; or the table's edge.
(define (step el r c dr dc edge?)
  (cond
    [(not edge?) (values (clamp-r el (+ r dr)) (clamp-c el (+ c dc)))]
    [else
     (define (in? r c) (and (< -1 r (data-rows el)) (< -1 c (ncols el))))
     (define (filled? r c) (not (string=? (grid-view-text-at el r c) "")))
     (define-values (nr nc) (values (+ r dr) (+ c dc)))
     (cond
       [(not (in? nr nc)) (values r c)]
       [(and (filled? r c) (filled? nr nc))
        (let loop ([r nr] [c nc])
          (if (and (in? (+ r dr) (+ c dc)) (filled? (+ r dr) (+ c dc))) (loop (+ r dr) (+ c dc)) (values r c)))]
       [else
        (let loop ([r nr] [c nc])
          (if (or (filled? r c) (not (in? (+ r dr) (+ c dc)))) (values r c) (loop (+ r dr) (+ c dc))))])]))

(define (move! el dr dc #:extend? [extend? #f] #:edge? [edge? #f])
  (define s (current el))
  (when s
    (cond
      [extend?
       (define-values (r c) (step el (grid-selection-end-row s) (grid-selection-end-column s) dr dc edge?))
       (select! el (grid-selection (grid-selection-row s) (grid-selection-column s) r c))]
      [else
       (define-values (r c) (step el (grid-selection-row s) (grid-selection-column s) dr dc edge?))
       (select! el (cell-selection r c))])))

(define (go-to! el r c #:extend? [extend? #f])
  (define s (current el))
  (when s
    (define r* (clamp-r el r)) (define c* (clamp-c el c))
    (select! el (if extend?
                    (grid-selection (grid-selection-row s) (grid-selection-column s) r* c*)
                    (cell-selection r* c*)))))

;; ---- editing ------------------------------------------------------------------------------------

;; The editor's state while a cell is being edited: (vector row column field-state new?), or #f. A new row is typed in the
;; line after the last, wherever that has gone since: rows that come meanwhile do not take its text.
(define (edit el)
  (define e (hash-ref (data el) 'edit #f))
  (if (and e (vector-ref e 3)) (vector (data-rows el) (vector-ref e 1) (vector-ref e 2) #t) e))
(define (with-draft e st) (vector (vector-ref e 0) (vector-ref e 1) st (vector-ref e 3)))
(define (grid-view-editing? el) (and (edit el) #t))
(define (grid-view-draft el) (let ([e (edit el)]) (and e (field-text (vector-ref e 2)))))

(define (editable-at? el r c)
  (and (element-enabled? el) (grid-view-takes-text? el r c)))

(define (set-edit! el v)
  (define before (grid-view-draft el))
  (if v (hash-set! (data el) 'edit v) (hash-remove! (data el) 'edit))
  (unless v (hash-remove! (data el) 'composition) (hash-remove! (data el) 'edit-scroll) (forget-drags! el))
  (invalidate! el '(paint accessibility))
  (define after (grid-view-draft el))
  (unless (equal? before after)
    (run-callback! el 'on-draft after)))

;; Starts editing the active cell with text (its own text when #f); #t when it started.
(define (grid-view-begin-edit! el [text #f])
  (define s (current el))
  (cond
    [(grid-view-editing? el) #t]
    [(and s (editable-at? el (grid-selection-row s) (grid-selection-column s)))
     (define r (grid-selection-row s)) (define c (grid-selection-column s))
     (grid-view-scroll-to! el r c)
     (set-edit! el (vector r c (make-field-state (or text (grid-view-text-at el r c)) #:line-breaks 'keep) (new-row? el r)))
     #t]
    [else #f]))

;; The editor's text from outside (a cell bar): starts editing when it is not, keeps the caret at the end.
(define (grid-view-set-draft! el text)
  (cond
    [(grid-view-editing? el)
     (define e (edit el))
     (unless (equal? text (field-text (vector-ref e 2)))
       (set-edit! el (with-draft e (make-field-state text #:line-breaks 'keep))))
     #t]
    [else (grid-view-begin-edit! el text)]))

(define (grid-view-cancel-edit! el) (when (grid-view-editing? el) (set-edit! el #f)))

;; Commits the draft: to the cell it was begun in, or with all? to every selected cell. An unchanged
;; single cell is no edit, and no text is no new row.
(define (grid-view-commit! el #:all? [all? #f])
  (define e (edit el))
  (when e
    (define r (vector-ref e 0)) (define c (vector-ref e 1))
    (define text (field-text (vector-ref e 2)))
    (define s (grid-view-selection el))
    (define range (if (and all? s) (grid-selection-range s) (grid-range r c r c)))
    (define f (property el 'on-edit))
    ;; a cell that went from under its editor (the rows changed), or may no longer be edited, takes no text:
    ;; the edit ends as a cancelled one does
    (define there? (and (not (vector-ref e 3)) (< r (data-rows el)) (< c (ncols el)) (grid-source-editable? (src el) r c)))
    ;; the application has the edit before the draft ends, so on-draft's #f finds the new text
    (when (and f there? (or all? (not (string=? text (grid-source-cell (src el) r c)))))
      (perform f (cell-edit range text)))
    (when (and (vector-ref e 3) (adds-rows? el) (< c (ncols el)) (not (string=? text "")))
      (run-callback! el 'on-row-add c text))
    (set-edit! el #f)))

(define (update-draft! el st)
  (define e (edit el))
  (set-edit! el (with-draft e st)))

(define (paste-draft! el)
  (define-values (row column) (let ([e (edit el)]) (values (vector-ref e 0) (vector-ref e 1))))
  (paste-clipboard! el (lambda (s)
                         (define e (edit el))
                         ;; only into the cell the paste was asked in
                         (when (and e (equal? (vector-ref e 0) row) (equal? (vector-ref e 1) column))
                           (update-draft! el (field-insert (vector-ref e 2) s #:event 'paste #:line-breaks 'keep))))))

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
     (update-draft! el (field-insert (vector-ref (edit el) 2) "\n" #:line-breaks 'keep #:time (event-time e))) #t]
    [(eq? k 'enter) (grid-view-commit! el) (move! el (if shift? -1 1) 0) #t]
    [(eq? k 'tab) (grid-view-commit! el) (move! el 0 (if shift? -1 1)) #t]
    [else
     (define st (vector-ref (edit el) 2))
     (define-values (moved side)
       (text-input-arrow st e (display-text (field-text st)) (editor-font el) (hash-ref (data el) 'affinity 'after)))
     (hash-set! (data el) 'affinity (if moved side 'after))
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
     (define r (text-input-edit (vector-ref (edit el) 2) edit*))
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
     (define n (grid-view-visible-rows el))
     (scroll-rows! el (- n))
     (move! el (- n) 0 #:extend? shift?) #t]
    [(eq? k 'tab) (move! el 0 (if shift? -1 1)) #t]
    [(and (eq? k 'enter) (not cmd?) (not (mod? e 'control)) (not (mod? e 'meta))) (grid-view-begin-edit! el) #t]
    [(and (memq k '(delete backspace)) (not cmd?))
     (define f (property el 'on-clear))
     (when (and f (property el 'on-edit) (element-enabled? el) (not (new-row? el (grid-selection-row s)))) (perform f (grid-selection-range s)))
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
       [(string=? t "") (hash-remove! (data el) 'composition) (invalidate! el '(paint)) #t]
       [(or (grid-view-editing? el) (grid-view-begin-edit! el ""))
        (hash-set! (data el) 'composition (vector t (text-event-start e) (text-event-length e)))
        (invalidate! el '(paint)) #t]
       [else #f])]
    [(commit)
     (hash-remove! (data el) 'composition)
     (cond
       [(string=? t "") (invalidate! el '(paint)) #t]
       [(grid-view-editing? el)
        (update-draft! el (field-insert (vector-ref (edit el) 2) t #:line-breaks 'keep #:time (event-time e))) #t]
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

;; The width that shows the widest text of column c among the rows in view and its heading.
(define (fit-width el c)
  (define font (look-ref (element-look el) 'font))
  (define bold (look-ref (element-look el 'header) 'font font))
  (define (w-of s f) (let-values ([(w h) (text-size (display-text s) f)]) w))
  (exact-ceiling
   (+ (* 2 pad) 2
      (for/fold ([m (w-of (grid-source-column-label (src el) c) font)]) ([r (in-list (shown-rows el))])
        (max m (w-of (grid-view-text-at el r c)
                     (if (eq? (kind-at el r c) 'header) bold font)))))))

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
  (define in-editor? (and (eq? (pointer-event-button e) 'left) (on-editor? el x y)))
  (when (and (grid-view-editing? el) (not edge) (not in-editor?)) (grid-view-commit! el))
  (define s (current el))
  (define last-r (last-row el)) (define last-c (sub1 (ncols el)))
  (cond
    [edge (hash-set! (data el) 'drag (vector 'resize edge x (col-w el edge)))]
    [in-editor? (press-editor! el x (pointer-event-clicks e) shift?)]
    [(not s) (void)]
    [(eq? what 'cell)
     (select! el (if shift? (grid-selection (grid-selection-row s) (grid-selection-column s) r c) (cell-selection r c)))
     (hash-set! (data el) 'drag (vector 'cells))]
    ;; the menu is for all the columns that are selected
    [(and (eq? what 'column-heading) (eq? (pointer-event-button e) 'right) (whole-columns? el c)) (void)]
    [(eq? what 'column-heading)
     (select! el (if shift?
                     (grid-selection 0 (grid-selection-column s) last-r c)
                     (grid-selection 0 c last-r c))
              #:scroll-to 'active)
     (hash-set! (data el) 'drag (vector 'columns))]
    [(eq? what 'row-heading)
     (select! el (if shift?
                     (grid-selection (grid-selection-row s) 0 r last-c)
                     (grid-selection r 0 r last-c))
              #:scroll-to 'active)
     (hash-set! (data el) 'drag (vector 'rows))]
    [(eq? what 'corner) (select! el (grid-selection 0 0 last-r last-c) #:scroll-to 'active)])
  #t)

(define (on-pointer-move el e)
  (define d (hash-ref (data el) 'drag #f))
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
                  (hash-remove! (data el) 'drag) (when (scroll-bar-release! el) (invalidate! el '(paint))) #t]
    [(click) (on-click el e)]
    [(context-menu) (heading-menu! el e)]
    [(wheel)
     (scroll-to-y! el (+ (scroll-y el) (* wheel-step (wheel-event-dy e))))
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
;;
;; In the element's data: 'cells-held, (cons event drag), from such a press until it moves or is let go; 'cells-out,
;; (vector data down across rows columns), the range on its way and where in it the press was; 'cells-drop, the place marked.

(struct grid-drop (over on-drop))
(define (make-grid-drop #:over over #:on-drop on-drop) (grid-drop over on-drop))

;; What a press at (x, y) of the view would drag: 'cells, 'rows, 'columns or #f.
(define (held-at el x y)
  (define s (and (or (property el 'drag-cells) (property el 'on-column-move)) (element-enabled? el) (not (grid-view-editing? el)) (not (on-bar? el x y))
                 (grid-view-selection el)))
  (define range (and s (grid-selection-range s)))
  (define-values (what r c) (if range (hit el x y) (values #f #f #f)))
  (define-values (top left bottom right)
    (if range
        (values (grid-range-top range) (grid-range-left range) (grid-range-bottom range) (grid-range-right range))
        (values 0 0 0 0)))
  (define cells? (property el 'drag-cells))
  (case what
    [(row-heading) (and cells? (<= top r bottom) (= left 0) (= right (sub1 (ncols el))) 'rows)]
    [(column-heading) (and (whole-columns? el c) (not (edge-at el x)) 'columns)]
    [(cell)
     (define cr (cell-rect el r c))
     ;; whether index i, whose near and far sides are at `at` and at + size, has the pointer p on a side of from ... to
     (define (on-side? p at size i from to)
       (or (and (<= (- p at) edge-grab) (or (= i from) (= i (add1 to))))
           (and (<= (- (+ at size) p) edge-grab) (or (= i to) (= i (sub1 from))))))
     (and cr cells?
          (or (and (<= top r bottom) (on-side? x (rect-x cr) (rect-w cr) c left right))
              (and (<= left c right) (on-side? y (rect-y cr) (rect-h cr) r top bottom)))
          'cells)]
    [else #f]))

;; Whether column c is selected whole.
(define (whole-columns? el c)
  (define s (grid-view-selection el))
  (define range (and s (positive? (data-rows el)) (grid-selection-range s)))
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
  (hash-remove! (data el) 'cells-held)
  (define what (held-at el x y))
  (define range (and what (grid-selection-range (grid-view-selection el))))
  (define f (property el 'drag-cells))
  (define d (and what (or (and f (perform #:default #f f what range))
                          (and (eq? what 'columns) (property el 'on-column-move) (own-column-drag el range)))))
  (and d (hash-set! (data el) 'cells-held (cons e d)) #t))
(define (let-cells-go! el)
  (begin0 (hash-ref (data el) 'cells-held #f) (hash-remove! (data el) 'cells-held)))

;; The element's #:drag: the held press moved.
(define (drag-cells el x y)
  (define held (let-cells-go! el))
  (define range (and held (grid-selection-range (grid-view-selection el))))
  (when range
    (define-values (what r c) (hit el x y #:clamp? #t))
    (define (within i from to) (if (exact-integer? i) (- (max from (min i to)) from) 0))
    (hash-set! (data el) 'cells-out
               (vector (drag-dragged (cdr held))
                       (within r (grid-range-top range) (grid-range-bottom range))
                       (within c (grid-range-left range) (grid-range-right range))
                       (add1 (- (grid-range-bottom range) (grid-range-top range)))
                       (add1 (- (grid-range-right range) (grid-range-left range))))))
  (and held (cdr held)))
;; The range of this grid's own that e drags, or #f.
(define (own-cells el e)
  (define out (hash-ref (data el) 'cells-out #f))
  (and out (eq? (vector-ref out 0) (drop-event-data e)) out))

;; The places to ask about for a drop at (x, y) of the view, the likeliest first.
(define (drop-places el e x y)
  (define-values (what r c) (hit el x y #:clamp? #t))
  (define-values (inside _r _c) (hit el x y))
  (define (row-line) (min (data-rows el) (if (> y (+ (row-top el r) (/ (row-h el) 2))) (add1 r) r)))
  (define (column-line) (if (> x (+ (column-left el c) (/ (col-w el c) 2))) (add1 c) c))
  (define (cell)
    (define out (own-cells el e))
    (define (placed i down count all) (max 0 (min (- i down) (- all count))))
    (if out
        (list 'cell (placed r (vector-ref out 1) (vector-ref out 3) (data-rows el)) (placed c (vector-ref out 2) (vector-ref out 4) (ncols el)))
        (list 'cell r c)))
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
  (if (< r (frozen el)) (+ (heading-h el) (* r (row-h el))) (- (+ (body-top el) (* (- r (frozen el)) (row-h el))) (scroll-y el))))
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
  (unless (equal? place (hash-ref (data el) 'cells-drop #f))
    (if place (hash-set! (data el) 'cells-drop place) (hash-remove! (data el) 'cells-drop))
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
    (set-cells-drop! el (and place (if (and out (eq? (car place) 'cell)) (append place (list (vector-ref out 3) (vector-ref out 4))) place)))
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
  (define m (if (pair? given) (menu given) (and (element? given) given)))
  (define b (element-absolute-bounds el))
  (define left (max (gutter-w el) (min (view-w el) (column-left el c))))
  (and m
       (begin
         (root-open-overlay! r m #:anchor (rect-translate (or at (rect (+ (view-x el) left) (heading-h el) 0 0)) (rect-x b) (rect-y b))
                             #:placement 'pointer #:focus m #:from el)
         #t)))

;; The mark, over the cells and the headings: a frame round the cells, or a line between two rows or columns.
(define (paint-cells-drop el g w h)
  (define at (hash-ref (data el) 'cells-drop #f))
  (define color (and at (look-ref (element-look el) 'focus (look-ref (element-look el) 'foreground))))
  (define hh (heading-h el)) (define gw (gutter-w el))
  (when color
    (match at
      [(list 'cell r c sizes ...)
       (define-values (rows columns) (if (pair? sizes) (values (car sizes) (cadr sizes)) (values 1 1)))
       (define top (if (< r (frozen el)) hh (body-top el)))
       (define x (column-left el c)) (define y (row-top el r))
       (call-with-clip g gw top (max 0 (- w gw)) (max 0 (- h top))
         (lambda ()
           (stroke-rect! g color 2 (+ x 1) (+ y 1) (- (columns-before el (+ c columns)) (columns-before el c) 2)
                         (- (* rows (row-h el)) 2))))]
      [(list 'before-row r)
       (define y (- (if (zero? r) hh (+ (row-top el (sub1 r)) (row-h el))) 1))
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
      (lambda () (call-with-translation g (view-x el) 0 (lambda () (paint-grid el g (view-w el) h)))))
    (paint-bars el g w h)))
;; The cells and the headings, in the view's coordinates; w is its width.
(define (paint-grid el g w h)
  (define look (element-look el))
  (define (part p) (element-look el p))
  (define-values (lines heading heading-sel header row-header section selected active editor)
    (values (part 'gridline) (part 'heading) (part 'heading-selected) (part 'header) (part 'row-header)
            (part 'section) (part 'selected) (part 'active) (part 'editor)))
  (define font (look-ref look 'font))
  (define ink (look-ref look 'foreground))
  (define line (look-ref lines 'border (look-ref look 'border)))
  (define (line! x y w h) (draw-look! g x y w h lines (lambda (g x y w h look) (when line (fill-rect! g line x y w h)))))
  (define s (src el))
  (define rh (row-h el))
  (define gw (gutter-w el))
  (define hh (heading-h el))
  (define rows (shown-rows el))
  (define cols (shown-columns el))
  (define sel (grid-view-selection el))
  (define range (and sel (grid-selection-range sel)))
  (define e (edit el))
  (define (text-in! t x y cw f color align)
    (define shown (fit-text (display-text t) (max 0 (- cw (* 2 pad))) f))
    (define-values (tw th) (text-size shown f))
    (define tx (case align
                 [(end) (- (+ x cw) pad tw)]
                 [(center) (+ x (floor (/ (- cw tw) 2)))]
                 [else (+ x pad)]))
    (draw-label! g shown (floor tx) (+ y (floor (/ (- rh th) 2))) f color))
  ;; what scrolls is cut where it goes under what does not: the headings, and the frozen rows
  (define top (body-top el))
  (define-values (frozen-rows body-rows) (partition (lambda (r) (< r (frozen el))) rows))
  (define (in-cells r draw)
    (define y (if (< r (frozen el)) hh top))
    (call-with-clip g gw y (max 0 (- w gw)) (max 0 (- (if (< r (frozen el)) top h) y)) draw))
  ;; the cells
  (define (paint-row r)
    (define y (row-y el r))
    (for ([p (in-list cols)])
      (define c (car p)) (define x (cdr p)) (define cw (col-w el c))
      (define kind (kind-at el r c))
      (define kl (case kind [(header) header] [(row-header) row-header] [(section) section] [else #f]))
      (define in? (and range (grid-range-contains? range r c)))
      (when (or in? kl) (draw-look! g x y cw rh (if in? selected kl) (fill-ground #f)))
      (unless (and e (= r (vector-ref e 0)) (= c (vector-ref e 1)))
        (text-in! (grid-view-text-at el r c) x y cw
                  (look-ref (or kl look) 'font font)
                  (cond [in? (look-ref selected 'foreground ink)] [kl (look-ref kl 'foreground ink)] [else ink])
                  (align-at el r c))
        ;; the line for a new row says what it is, until it is typed in
        (when (and (zero? c) (new-row? el r) (not in?))
          (text-in! (word 'new-row) x y cw font (look-ref heading 'foreground ink) 'start)))
      (line! (+ x cw -1) y 1 rh)
      (line! x (+ y rh -1) cw 1)))
  (for ([rs (in-list (list body-rows frozen-rows))] #:when (pair? rs))
    (in-cells (car rs) (lambda () (for-each paint-row rs))))
  ;; the line under the frozen rows
  (when (and line (positive? (frozen el)))
    (fill-rect! g (look-ref heading 'border line) gw (- (body-top el) 1) (- w gw) 1))
  ;; the active cell's ring, and the editor over it
  (when sel
    (define r (grid-selection-row sel)) (define c (grid-selection-column sel))
    (define cr (cell-rect el r c))
    (when (and cr (not e))
      (define ring (if (active? el) (look-ref look 'focus) (look-ref active 'border (look-ref look 'focus))))
      (define (draw-active! g x y w h look) (stroke-rect! g ring 2 (+ x 1) (+ y 1) (- w 2) (- h 2)))
      (in-cells r (lambda () (draw-look! g (rect-x cr) (rect-y cr) (rect-w cr) (rect-h cr) active draw-active!)))))
  (when e
    (define cr (cell-rect el (vector-ref e 0) (vector-ref e 1)))
    (when cr (in-cells (vector-ref e 0) (lambda () (paint-editor! el g cr e editor)))))
  ;; the headings: letters across the top, numbers down the side, the corner
  (when (headings? el)
    (define hink (look-ref heading 'foreground ink))
    (define hline (look-ref heading 'border line))
    (draw-look! g 0 0 w hh heading (fill-ground #f))
    (draw-look! g 0 0 gw h heading (fill-ground #f))
    (define (paint-letters)
      (for ([p (in-list cols)])
        (define c (car p)) (define x (cdr p)) (define cw (col-w el c))
        (define on? (and range (<= (grid-range-left range) c (grid-range-right range))))
        (when on? (draw-look! g x 0 cw hh heading-sel (fill-ground #f)))
        (text-in! (grid-source-column-label s c) x 0 cw font (if on? (look-ref heading-sel 'foreground hink) hink) 'center)
        (when hline (fill-rect! g hline (+ x cw -1) 0 1 hh))))
    (call-with-clip g gw 0 (max 0 (- w gw)) hh paint-letters)
    (define (paint-number r)
      (define y (row-y el r))
      (define on? (and range (<= (grid-range-top range) r (grid-range-bottom range))))
      (when on? (draw-look! g 0 y gw rh heading-sel (fill-ground #f)))
      (text-in! (grid-view-row-label el r) 0 y gw font (if on? (look-ref heading-sel 'foreground hink) hink) 'end)
      (when hline (fill-rect! g hline 0 (+ y rh -1) gw 1)))
    (call-with-clip g 0 top gw (max 0 (- h top)) (lambda () (for-each paint-number body-rows)))
    (for-each paint-number frozen-rows)
    (when hline
      (fill-rect! g hline 0 (- hh 1) w 1)
      (fill-rect! g hline (- gw 1) 0 1 h)))
  (paint-cells-drop el g w h)
  (when (and (zero? (nrows el)) (property el 'empty))
    (text-in! (property el 'empty) gw hh (- w gw) font (look-ref heading 'foreground ink) 'start)))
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

;; The pointer in the editor. Its place, its text and how far that is scrolled are those that paint-editor! drew.
(define (on-editor? el x y)
  (define e (edit el))
  (define cr (and e (cell-rect el (vector-ref e 0) (vector-ref e 1))))
  (and cr (rect-contains? (struct-copy rect cr [w (editor-width el (display-text (field-text (vector-ref e 2))) (editor-font el) cr)]) x y)
       (>= x (gutter-w el)) (>= y (if (< (vector-ref e 0) (frozen el)) (heading-h el) (body-top el)))))
;; proc: a procedure of text-input-press's arguments from the text as it is drawn to x
(define (in-editor el x proc)
  (define e (edit el))
  (define cr (cell-rect el (vector-ref e 0) (vector-ref e 1)))
  (define s (display-text (field-text (vector-ref e 2)))) (define font (editor-font el))
  (when cr
    (proc (vector-ref e 2) s font (hash-ref (data el) 'edit-scroll #f)
          (max 0 (- (editor-width el s font cr) (* 2 box-pad-x))) (- x (rect-x cr) box-pad-x))))
;; Whether (x, y) is on the draft's selection as it was last drawn.
(define (on-draft-selection? el x y)
  (and (element-enabled? el) (not (on-bar? el x y)) (on-editor? el x y) (hash-ref (data el) 'selection-drawn? #f)
       (in-editor el x text-input-on-selection?)))
;; The draft, for dragging its text and dropping text on it: private/text-drag.rkt.
(define (line-of el)
  (text-line (lambda () (let ([e (edit el)]) (and e (vector-ref e 2))))
             (lambda (x) (in-editor el (- x (view-x el)) (lambda (st s font scroll w x) (text-input-hit s font scroll w x))))
             (lambda (st) (place-in-editor! el st 'before))
             (lambda () (hash-ref (data el) 'composition #f))
             'keep
             (lambda () (grid-view-commit! el))))
(define (drop-of el)
  (if (grid-view-editing? el)
      (text-line-drop el (line-of el) #:at? (lambda (x y) (let ([x (- x (view-x el))]) (and (not (on-bar? el x y)) (on-editor? el x y)))))
      (cells-drop-of el)))
(define (place-in-editor! el st side)
  (hash-set! (data el) 'affinity side)
  (update-draft! el st))
(define (press-editor! el x clicks extend?)
  (in-editor el x
    (lambda (st s font scroll w x)
      (cond
        [extend? (drag-in! el st (list 1 0 0 #f) s font scroll w x)
                 (hash-set! (data el) 'drag (vector 'text (list 1 0 0 #f)))]
        [else (define-values (new press side) (text-input-press st s font scroll w x clicks))
              (hash-set! (data el) 'drag (vector 'text press))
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
  (define st (vector-ref e 2))
  (define font (look-ref editor 'font))
  (define comp (hash-ref (data el) 'composition #f))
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
  (define affinity (if comp 'before (hash-ref (data el) 'affinity 'after)))
  (define scroll (text-input-scroll shown* font (hash-ref (data el) 'edit-scroll #f) caret (max 0 (- ew (* 2 box-pad-x))) affinity))
  (hash-set! (data el) 'edit-scroll scroll)
  (define caret-rect
    (call-with-translation g (rect-x cr) (rect-y cr)
      (lambda ()
        (draw-text-input! g ew (rect-h cr) shown* scroll a b caret
                          box (element-look el 'editor-selection) box
                          #:ring (ring-look el box) #:focused? (active? el) #:marked marked #:affinity affinity
                          #:drop-at (and (not comp) (drop-mark el))))))
  (hash-set! (data el) 'selection-drawn? (and (active? el) (not comp) (< from to)))
  (hash-set! (data el) 'caret-rect
             (rect (+ (view-x el) (rect-x cr) (rect-x caret-rect)) (+ (rect-y cr) (rect-y caret-rect))
                   (rect-w caret-rect) (rect-h caret-rect))))

;; ---- size ---------------------------------------------------------------------------------------

(define (intrinsic el)
  (follow! el)
  (define cols (min 5 (ncols el)))
  (size (+ (gutter-w el) (for/sum ([c (in-range cols)]) (col-w el c)) 1)
        (+ (heading-h el) (* (row-h el) (max 3 (min 10 (nrows el)))) 1)))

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
  (string-join (for/list ([c (in-range (ncols el))]) (grid-view-text-at el r c)) "\t"))

;; ---- accessibility ------------------------------------------------------------------------------

(define (a11y-rows el)
  (define s (src el))
  (define sel (grid-view-selection el))
  (define range (and sel (grid-selection-range sel)))
  (define left (view-x el))
  (define cols (for/list ([p (in-list (shown-columns el))]) (cons (car p) (+ left (cdr p)))))
  (define rh (row-h el)) (define gw (gutter-w el)) (define w (view-w el))
  (define (cell-node r c x y)
    (define key (list 'cell r c))
    (define t (grid-view-text-at el r c))
    (define kind (kind-at el r c))
    (define new? (new-row? el r))
    (vnode key (if (eq? kind 'header) 'column-header (if (eq? kind 'row-header) 'row-header 'cell))
           t #:value t
           #:bounds (rect x y (col-w el c) rh)
           #:states (if (and range (grid-range-contains? range r c)) '(selected) '())
           #:row-index r #:column-index c
           #:presents (and (not new?) (grid-source-presents s r c)) #:text (lambda () (grid-view-text-at el r c))
           #:actions (let ([a (hasheq 'select (lambda (arg) (when (and (< r (nrows el)) (< c (ncols el))) (select! el (cell-selection r c)))))])
                       (if (editable-at? el r c)
                           (hash-set a 'set-value
                                     (lambda (v)
                                       (define f (property el 'on-edit))
                                       (cond
                                         [new? (when (and (string? v) (not (string=? v ""))) (run-callback! el 'on-row-add c v))]
                                         [(and f (string? v)) (perform f (cell-edit (grid-range r c r c) v))])))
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
   (for/list ([r (in-list (shown-rows el))])
     (define y (row-y el r))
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
                        (for/list ([p (in-list cols)]) (cell-node r (car p) (cdr p) y)))))))

(define-element grid-view
  #:style-names (#:parts (gridline heading heading-selected header row-header section selected active editor editor-selection scroll-bar))
  #:keeps '(top left down across edit)
  #:properties (append look-properties
                  (properties [source (vector-grid-source '()) measure paint accessibility #:contract grid-source?]
                              [selection #f paint accessibility #:contract (or/c #f grid-selection?)]
                              [frozen-rows 0 paint accessibility #:contract exact-nonnegative-integer?]
                              [headings? #t measure paint accessibility #:contract boolean?]
                              [row-height #f measure paint #:contract (or/c #f (>/c 0))]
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
                              [on-draft #f #:contract (or/c #f (takes/c (-> (or/c #f string?) any)))]
                              [on-key #f #:contract (or/c #f (takes/c (-> key-event? any/c)))]
                              [drag-cells #f #:contract (or/c #f (takes/c (-> (or/c 'cells 'rows 'columns) grid-range? (or/c #f drag?))))]
                              [drop-cells #f #:contract (or/c #f grid-drop?)]))
  #:content 'source
  #:intrinsic intrinsic
  #:paint paint
  #:pans (lambda (el) '(x y))
  #:on-event on-event
  #:drag (lambda (el x y) (or (drag-selection el (line-of el)) (drag-cells el (- x (view-x el)) y)))
  #:drop drop-of
  #:cursor (lambda (el x y)
             (define d (and (has-state? el 'pressed) (hash-ref (data el) 'drag #f)))
             (cond [d (case (vector-ref d 0) [(resize) 'col-resize] [(text) 'text] [else 'default])]
                   [(selection-held? el) 'default]
                   [(held-at el (- x (view-x el)) y) 'grab]
                   [(and (not (on-bar? el x y)) (on-editor? el (- x (view-x el)) y))
                    (if (on-draft-selection? el (- x (view-x el)) y) 'default 'text)]
                   [(and (< y (heading-h el)) (not (on-bar? el x y)) (edge-at el x)) 'col-resize]
                   [else 'default]))
  #:edits (lambda (el)
            (cond [(not (element-enabled? el)) (hasheq)]
                  [(grid-view-editing? el) (field-edits (vector-ref (edit el) 2))]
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
