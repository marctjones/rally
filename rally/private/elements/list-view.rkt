#lang racket/base
;; list-view (layer 4; primitive): one collection of rows over an item source (item-source.rkt), with a
;; selection, keyboard navigation, type-ahead and an optional hierarchy. A list, a tree, a menu and a
;; tab strip are this element with a different role, which picks the navigation profile:
;;
;;   'list      Up, Down, Page Up, Page Down, Home, End; Return or a double click activates
;;   'tree      the list's keys, plus Right (open, then first child) and Left (close, then parent);
;;              a chevron per branch; a double click opens or closes and activates
;;   'menu      the selection follows the pointer and wraps; disabled rows and separators are
;;              skipped; a click, Return or Space activates; details (shortcuts) at the end
;;   'tab-list  horizontal: Left and Right (mirrored right to left) select and wrap, Home, End
;;   'list-box  the list's keys; a single click activates (a choice's list of choices)
;;
;; #:activate-on 'click makes one click activate a list or tree row too (a sidebar of files, where a
;; click opens one); a click on a chevron still only opens or closes.
;;
;;   (list-view #:source (tree-source roots children #:label name-of #:key path-of) #:role 'tree
;;          #:expanded (hash) #:selected key
;;          #:on-select (lambda (item) ...) #:on-activate (lambda (item) ...)
;;          #:on-expand (lambda (item open?) ...))
;;   (list-view #:source (list-source cmds #:label name #:cells (lambda (c) (list (category c) (keys c))))
;;              #:columns '(("Command" #f) ("Category" 120) ("Shortcut" 120)) #:empty "No commands")
;;   a plain list with columns: the label is the first, the source's cells the rest; a non-empty
;;   heading adds a heading row. #:empty is what the list says when it has no rows.
;;   (list-view-select! el key)  (list-view-scroll-to! el key)  (list-view-rows el)  (list-view-expand! el key open?)  (list-view-top el)
;;
;; A list or tree is virtualized: only the rows in
;; view are drawn or reported to assistive technology, so 100,000 rows cost what 30 do, whatever height each is
;; (#:row-height). It has a scroll bar when not every row is in view, and scrolls by
;; pixels, so the first and the last row may show in part; the keys bring the selected row fully into view. A menu, a tab
;; strip and a choice's list measure every row and show them all. Selection and open rows
;; are keys, so they survive the source changing under them; closing a branch over the selection
;; moves it to the row that closed. Like every control, it reports changes through its callbacks
;; and does not write into signals it is given.
;;
;; Two motions, each by a transition that names it (rally #275): the list's own style says how long a notch of a wheel takes, 'scroll
;; (a trackpad's scrolling is followed as it comes), and the part 'indicator how the mark goes to the row selected next, 'place.
;;
;; Element style parts ('list-view by default; menus use 'menu, tab strips 'tab-list): 'selected,
;; 'scroll-bar (its background is the thumb), 'hover, 'selected-hover (row backgrounds and text), 'indicator (the selected row's accent mark),
;; 'expander (the chevron), 'detail (a shortcut), 'disabled (a disabled row's text).
(require racket/contract/base racket/math racket/string racket/list racket/set (only-in "../tree/keys.rkt" current-key-os)
         "../base/geom.rkt" "../drawing/gfx.rkt" "../tree/element.rkt" "../mechanisms/layout.rkt" "../tree/semantics.rkt" "../runtime/element-services.rkt" "../runtime/moving.rkt" "../mechanisms/input.rkt" "../runtime/behavior.rkt"
         "../mechanisms/item-source.rkt" "../mechanisms/items.rkt" (only-in "../tree/signal.rkt" signal-observe-weakly! signal-drop) "../tree/drag.rkt" (only-in "../tree/invoker.rkt" invoke-callback) "../drawing/icon.rkt" (only-in "../mechanisms/accessibility.rkt" vnode)
         (only-in "../drawing/look.rkt" text-size fit-text draw-label! draw-label-mark!) "../base/row-scroll.rkt" "../paint-kit/scroll-bar.rkt"
         "../mechanisms/style.rkt" "../paint-kit/base.rkt")
(provide list-view list-view-type list-view-style-names popup-list-style-names tab-list-style-names list-view?
         column/c
         (contract-out [list-view-rows (-> list-view? rows?)]
                       [list-view-role (-> list-view? symbol?)]
                       [list-view-top (-> list-view? exact-nonnegative-integer?)]
                       [list-view-visible-rows (-> list-view? exact-nonnegative-integer?)]
                       [list-view-scroll-to! (-> list-view? any/c any)]
                       [list-view-expand! (-> list-view? any/c boolean? any)]
                       [list-view-select! (-> list-view? any/c boolean?)]
                       [list-view-row-rect (-> list-view? exact-nonnegative-integer? rect?)]
                       [list-view-row-at (-> list-view? real? real? (or/c #f exact-nonnegative-integer?))]
                       [rename make-row-drop row-drop
                               (-> #:over (-> drop-event? any/c place/c (or/c #f drop-action/c))
                                   #:on-drop (-> drop-event? drop-action/c any/c place/c any)
                                   row-drop?)]
                       [row-drop? (-> any/c boolean?)]))

(define place/c (or/c 'before 'on 'after))
;; an immutable set that compares with equal?: checked without a walk of its members, which may be every row
(define keys/c (flat-named-contract 'immutable-set-of-keys (lambda (v) (and (set? v) (set-equal? v) (not (set-mutable? v)) (not (set-weak? v))))))
(define indent 16) (define chevron 12) (define icon-size 16) (define gap 6)
(define menu-pad 4) (define sep-h 9) (define tab-pad 12)

;; ---- rows and geometry --------------------------------------------------------------------------

;; The rows as the source's data is now. Rows are kept for a source and a set of open rows; where the data
;; says how it changes (items.rkt), they are brought up to date by what changed, a tree's too (#137, #221), so that
;; the rows in view and the selection stay where they are.
(define (list-view-rows el)
  (define src (property el 'source)) (define ex (property el 'expanded))
  (define c (hash-ref (element-data el) 'rows #f))
  (define (make!)
    (define rs (source-rows src ex))
    (hash-set! (element-data el) 'rows (list src ex rs))
    (hash-remove! (element-data el) 'extents) (hash-remove! (element-data el) 'ordinals)
    (hash-remove! (element-data el) 'selected-at)
    (hash-remove! (element-data el) 'hover)
    (hash-remove! (element-data el) 'placed)
    (follow! el rs)
    rs)
  (cond
    [(and c (eq? (car c) src) (eq? (cadr c) ex))
     (define rs (caddr c))
     (define changes (rows-changes! rs))
     (cond [(null? changes) rs]
           [(eq? changes 'reset)
            ;; Too much changed to tell, so where the reader was is found again from the rows that were in view
            ;; (remembered when painted). Those that are still there, in the order they had: the order was kept
            ;; (a search, a tree that changed), and the first of them stays where it was on screen. In another
            ;; order (a sort) a place means nothing: the selected row stays where it was if it was in view, and
            ;; otherwise the list stays as far down as it was.
            (define was (hash-ref (element-data el) 'in-view #f))
            (define new (make!))
            (define (again key) (rows-index new key))
            (define survivors
              (if was
                  (for*/list ([(key offset) (in-parallel (in-list (car was)) (in-naturals))] [i (in-value (again key))] #:when i)
                    (cons offset i))
                  '()))
            (define order-kept? (and (pair? survivors) (apply < -1 (map cdr survivors))))
            (define selected (and was (cdr was) (again (cadr was))))
            ;; the row that is first in view (how much of it is above the view stays as it was)
            (define top (cond
                          [order-kept? (and (not (at-start? el)) (max 0 (- (cdar survivors) (caar survivors))))]
                          [selected (max 0 (- selected (cddr was)))]
                          [else #f]))
            (when top (hash-set! (element-data el) 'top top))
            (keep-scroll! el)
            new]
           [else
            (changed! el changes)
            ;; a branch that came or went is another signal to hear, or one fewer
            (unless (eq? (rows-watch rs) (hash-ref (element-data el) 'follows '())) (follow! el rs))
            rs])]
    [else (make!)]))

;; While el is in a window, a change of the data asks for a frame; the frame reads the rows, which catch up.
(define (follow! el rs)
  (define signals (rows-watch rs))
  ;; data that never changes: nothing to hear, and the link for the rows before these ends
  (when (or (pair? signals) (pair? (hash-ref (element-data el) 'follows '())))
    (hash-set! (element-data el) 'follows signals)
    (link! el 'rows
           (lambda ()
             ;; el is held weakly, as a bound property's observer holds it (tree/element.rkt)
             (define wb (make-weak-box el))
             (define (heard _)
               (define el (weak-box-value wb))
               (if el (invalidate! el (if (measured? el) '(measure paint accessibility) (shown-changed el))) signal-drop))
             (define stops (for/list ([s (in-list signals)]) (signal-observe-weakly! s heard)))
             (lambda () (for-each (lambda (stop) (stop)) stops))))))

;; Whether the list is scrolled to its start.
(define (at-start? el)
  (and (zero? (hash-ref (element-data el) 'top 0)) (zero? (hash-ref (element-data el) 'shift 0))))

;; The data changed, and the rows with it. The row at the top stays where it is (unless the list is at its start, where what
;; is new at the start shows; and a top row that was moved away leaves the view where it is), the selected row
;; is found where it went, and so is the row under the pointer.
(define (changed! el changes)
  (define data (element-data el))
  (hash-remove! data 'extents) (hash-remove! data 'ordinals)
  (hash-remove! data 'chosen-range)
  ;; an item that changed inside is the same item: its row's element is made again
  (define updated
    (let loop ([cs changes] [acc '()])
      (cond
        [(null? cs) acc]
        [(eq? (items-change-kind (car cs)) 'update)
         (define c (car cs))
         (if (> (+ (length acc) (items-change-count c)) 256)
             #t            ; more than is worth following one by one: every row in view is asked for again
             (loop (cdr cs)
                   (for/fold ([acc acc]) ([i (in-range (items-change-at c) (+ (items-change-at c) (items-change-count c)))])
                     (define j (for/fold ([j i]) ([later (in-list (cdr cs))]) (and j (items-index-after j later))))
                     (if j (cons j acc) acc))))]
        [else (loop (cdr cs) acc)])))
  (unless (null? updated)
    (hash-update! data 'row-views-stale
                  (lambda (before) (if (or (eq? updated #t) (eq? before #t)) #t (append updated before)))
                  '()))
  (define (follow i) (for/fold ([i i]) ([c (in-list changes)]) (and i (items-index-after i c))))
  (define start? (at-start? el))
  (define top
    (for/fold ([t (hash-ref data 'top 0)]) ([c (in-list changes)])
      (cond [start? 0]
            [(and (eq? (items-change-kind c) 'move) (< (- t (items-change-at c)) (items-change-count c)) (>= t (items-change-at c))) t]
            [else (or (items-index-after t c) (items-change-at c))])))
  (define hover (hash-ref data 'hover #f))
  (when hover (hash-set! data 'hover (follow hover)))
  ;; rows the layout placed are where they were until it runs again
  (hash-update! data 'placed
                (lambda (placed)
                  (for*/list ([p (in-list placed)] [i (in-value (follow (placed-row-index p)))] #:when i)
                    (placed-row i (placed-row-y p) (placed-row-height p))))
                '())
  (define at (hash-ref data 'selected-at #f))
  (when at
    (define at*
      (if (cdr at)
          (follow (cdr at))
          (arrived el (car at) changes)))     ; no row had the key: only one that is new or changed can
    (cond [(eq? at* 'unknown) (hash-remove! data 'selected-at)]
          [(or at* (not (cdr at))) (hash-set! data 'selected-at (cons (car at) at*))]
          [else (hash-remove! data 'selected-at)]))   ; its row is gone; the key may be another row's now
  (hash-set! data 'top top)
  (keep-scroll! el))

;; Where a row with key is among the rows that changes put in or changed: its index now, #f, or 'unknown
;; when that is more rows than is worth reading one by one.
(define (arrived el key changes)
  (define rs (hash-ref (element-data el) 'rows))
  (define now (caddr rs))
  (define fresh
    (for/sum ([c (in-list changes)]) (if (memq (items-change-kind c) '(insert update)) (items-change-count c) 0)))
  (cond
    [(> fresh 256) 'unknown]
    [else
     (let loop ([cs changes])
       (cond
         [(null? cs) #f]
         [(memq (items-change-kind (car cs)) '(insert update))
          (define c (car cs))
          (or (for/or ([i (in-range (items-change-at c) (+ (items-change-at c) (items-change-count c)))])
                (define j (for/fold ([j i]) ([later (in-list (cdr cs))]) (and j (items-index-after j later))))
                (and j (< j (rows-count now)) (equal? (source-row-key (rows-ref now j)) key) j))
              (loop (cdr cs)))]
         [else (loop (cdr cs))]))]))

(define (n-rows el) (rows-count (list-view-rows el)))
(define (src el) (property el 'source))
(define (list-view-role el)
  (or (property el 'role) (if (source-tree? (src el)) 'tree 'list)))
(define (horizontal? el) (eq? (list-view-role el) 'tab-list))
(define (menu? el) (eq? (list-view-role el) 'menu))
(define (row-h el)
  (define asked (property el 'row-height))
  (or (and (real? asked) asked)
      (+ (look-ref (element-look el) 'control-height 24) (if (menu? el) 4 0))))

;; Columns: #f, or a list of (list heading width) or (list heading width align), the first the label's, the rest the
;; source's cells; a width of #f takes what the fixed ones leave. align is 'start, 'center or 'end, for a heading and
;; what is under it (rally #304). A heading row shows when any heading is
;; non-empty (a plain list only).
(define column/c
  (let ([width/c (or/c #f (>/c 0))])
    (or/c (list/c string? width/c) (list/c string? width/c (or/c 'start 'center 'end)))))
(define (columns el) (and (not (measured? el)) (property el 'columns)))
(define (column-align c) (if (pair? (cddr c)) (caddr c) 'start))
(define (aligned c room used)          ; how far in something so wide starts
  (case (column-align c) [(start) 0] [(center) (max 0 (floor (/ (- room used) 2)))] [else (max 0 (- room used))]))
(define (header-h el)
  (define cs (columns el))
  (if (and cs (for/or ([c (in-list cs)]) (positive? (string-length (car c))))) (row-h el) 0))
(define (inset-of el) (look-ref (element-look el) 'padding-x))   ; a row's text from the list's sides
(define (column-spans el w)
  (define inset (inset-of el))
  (define cs (columns el))
  (define fixed (for/sum ([c (in-list cs)]) (or (cadr c) 0)))
  (define flex (max 1 (for/sum ([c (in-list cs)]) (if (cadr c) 0 1))))
  (define avail (max 0 (- w (* 2 inset) fixed)))
  (for/fold ([x inset] [acc '()] #:result (reverse acc)) ([c (in-list cs)])
    (define cw (or (cadr c) (/ avail flex)))
    (values (+ x cw) (cons (cons x cw) acc))))
;; ---- sorting by a heading (rally #219) -------------------------------------------------------------------
;; The application sorts (items-sort under the source); the list tells a click on a heading and shows a mark.
;;   #:sorted  #f or (cons column direction): what the rows are sorted by now, 'ascending or 'descending
;;   #:on-sort (column direction -> any): a click on a heading. The sorted column's asks for the other
;;       direction, another's for 'ascending.
(struct heading-key (column) #:transparent)     ; a heading's node key: no row of an application's has it
(define (heading-at el x y)
  (and (property el 'on-sort) (< -1 y (header-h el))
       (let* ([w (rect-w (element-bounds el))] [sx (if (eq? (property el 'direction) 'rtl) (- w x) x)])
         (for/first ([span (in-list (column-spans el w))] [c (in-list (columns el))] [i (in-naturals)]
                     #:when (and (<= (car span) sx) (< sx (+ (car span) (cdr span))) (positive? (string-length (car c)))))
           i))))
(define (sort-by! el column)
  (define now (property el 'sorted))
  (run-callback! el 'on-sort column (if (and now (eqv? (car now) column) (eq? (cdr now) 'ascending)) 'descending 'ascending)))
(define (heading-nodes el)
  (cond
    [(and (property el 'on-sort) (positive? (header-h el)))
     (define w (rect-w (element-bounds el)))
     (define now (property el 'sorted))
     (define rtl? (eq? (property el 'direction) 'rtl))
     (for/list ([span (in-list (column-spans el w))] [c (in-list (columns el))] [i (in-naturals)]
                #:when (positive? (string-length (car c))))
       (vnode (heading-key i) 'column-header (car c)
              #:bounds (rect (if rtl? (- w (car span) (cdr span)) (car span)) 0 (cdr span) (header-h el))
              #:states (cond [(not (and now (eqv? (car now) i))) '()]
                             [(eq? (cdr now) 'ascending) '(sorted-ascending)]
                             [else '(sorted-descending)])
              #:actions (hasheq 'press (lambda (arg) (sort-by! el i)))))]
    [else '()]))

;; The keyboard's way to a heading (rally #292): Up from the first row goes to the headings, where Left and Right
;; move, Space or Return presses, and Down or Escape goes back. 'heading in the element's data: the column the
;; keyboard is on, while it is on one. The selection stays as it is meanwhile.
(define (heading-on el)
  (define i (hash-ref (element-data el) 'heading #f))
  (and i (property el 'on-sort) (positive? (header-h el)) (member i (titled-columns el)) i))
(define (titled-columns el)
  (for/list ([c (in-list (or (columns el) '()))] [i (in-naturals)] #:when (positive? (string-length (car c)))) i))
(define (set-heading! el i)
  (unless (eqv? i (hash-ref (element-data el) 'heading #f))
    (if i (hash-set! (element-data el) 'heading i) (hash-remove! (element-data el) 'heading))
    (invalidate! el '(paint accessibility))))
;; A key while the keyboard is on a heading: #t when it was the headings'. k has Left and Right as the list reads.
(define (heading-key! el k mods)
  (define on (heading-on el))
  (define titled (titled-columns el))
  (define (step d)
    (define at (+ (index-of titled on) d))
    (when (< -1 at (length titled)) (set-heading! el (list-ref titled at))))
  (cond
    [(not (null? mods)) (set-heading! el #f) #f]
    [(eq? k 'left) (step -1) #t]
    [(eq? k 'right) (step 1) #t]
    [(memv k '(#\space space enter)) (sort-by! el on) #t]
    [(memq k '(down escape))
     (set-heading! el #f)
     (let ([sel (selected-index el)]) (when sel (scroll-to-index! el sel)))     ; back to a row that shows
     #t]
    [(eq? k 'up) #t]
    [else (set-heading! el #f) #f]))

(define (sep? el i) (source-separator? (src el) (source-row-item (rows-ref (list-view-rows el) i))))
(define (enabled-row? el i)
  (and i (< -1 i (n-rows el)) (source-enabled? (src el) (source-row-item (rows-ref (list-view-rows el) i)))))

;; Measured rows: every row's start and extent along the axis, for a menu, a tab strip and a choice's list, which show
;; every row. #f for a list or a tree, which shows those in view.
(define (measured? el) (or (horizontal? el) (menu? el) (eq? (list-view-role el) 'list-box)))
(define (extents el)
  (and (measured? el)
       (let ([rs (list-view-rows el)])      ; first, since rows that caught up with their data have no extents
         (hash-ref! (element-data el) 'extents
                  (lambda ()
                    (define font (look-ref (element-look el) 'font))
                    ;; a tab has room for its label in the font of the selected one too, so that choosing one moves no other
                    (define chosen (look-ref (element-look el 'selected) 'font font))
                    (define (label-w s) (let-values ([(w h) (text-size s font)] [(cw ch) (text-size s chosen)]) (max w cw)))
                    (define h? (horizontal? el))
                    (for/fold ([at (if h? 4 (if (menu? el) menu-pad 0))] [acc '()] #:result (list->vector (reverse acc)))
                              ([i (in-range (rows-count rs))])
                      (define it (source-row-item (rows-ref rs i)))
                      (define e
                        (cond [(source-separator? (src el) it) sep-h]
                              [h? (+ (* 2 tab-pad) (exact-ceiling (label-w (source-label (src el) it))) (if (source-icon (src el) it) (+ icon-size gap) 0))]
                              [else (row-h el)]))
                      (values (+ at e) (cons (cons at e) acc))))))))

;; ---- rows of any height (rally #138) ---------------------------------------------------------------
;;
;;   #:row-height   a number: every row's; #f: the style's control-height
;;                  (lambda (item) ...): each row's own
;;                  'content: each row's element (#:row) says, laid out at the width the row has
;; and a separator is sep-h high. Where the list is scrolled to is kept by row: 'top, the first row in view, and
;; 'shift, how much of it is above the view, in pixels and parts of one (a trackpad moves by less than a pixel at a
;; time). So a height that changes elsewhere, or rows put in above, leave the same row at the top; and every place is
;; found by walking from there (base/row-scroll.rkt), so only rows in view or passed on the way are asked how high
;; they are. A row that is 'content high is known by laying out its element, so there the layout does the walking:
;; what moves the list ('moves in its data) waits for it, and the rows in view are the ones it placed ('placed).
(define (content-height? el) (and (eq? (property el 'row-height) 'content) (not (measured? el))))
(define (height-of el)
  (define asked (property el 'row-height))
  (define rs (list-view-rows el))
  (define usual (row-h el))
  (define (item i) (source-row-item (rows-ref rs i)))
  (define rows-height
    (cond
      [(procedure? asked)
       (lambda (i)
         (define h (asked (item i)))
         (unless (and (rational? h) (positive? h))
           (raise-arguments-error 'list-view "#:row-height did not give a height, a number more than 0" "item" (item i) "it gave" h))
         h)]
      [(eq? asked 'content)      ; the rows in view; a guess for another, which only list-view-row-rect asks about
       (define placed (for/hasheqv ([p (in-list (hash-ref (element-data el) 'placed '()))]) (values (placed-row-index p) (placed-row-height p))))
       (lambda (i) (hash-ref placed i usual))]
      [else (lambda (i) usual)]))
  (if (source-has-separators? (src el))
      (lambda (i) (if (sep? el i) sep-h (rows-height i)))
      rows-height))

;; The height there is for rows, h being the list's: a layout that is about to give it another says which.
(define (rows-room el [h (rect-h (element-bounds el))]) (max (row-h el) (- h (header-h el))))
;; The rows first: changes they have to tell move the place with them.
(define (kept-place el)
  (list-view-rows el)
  (values (hash-ref (element-data el) 'top 0) (hash-ref (element-data el) 'shift 0)))
(define (keep-place! el top shift)
  (hash-set! (element-data el) 'top top)
  (hash-set! (element-data el) 'shift shift))
;; -> top, shift: kept to what there is to scroll now
(define (place el [h (rect-h (element-bounds el))])
  (define-values (top shift) (kept-place el))
  (if (content-height? el) (values top shift) (settle top shift (n-rows el) (height-of el) (rows-room el h))))
;; The rows that show, in part or whole, y from where the rows start. What is drawn, and what the pointer is on, is at
;; whole pixels.
(define (rows-shown el [h (rect-h (element-bounds el))])
  (cond
    [(content-height? el)
     (define n (n-rows el))      ; rows that went since they were placed: the next layout places what there is
     (filter (lambda (p) (< (placed-row-index p) n)) (hash-ref (element-data el) 'placed '()))]
    [else
     (define-values (top shift) (place el h))
     (rows-from top (exact-round shift) (n-rows el) (height-of el) (max 0 (- h (header-h el))))]))
(define (list-view-top el)
  (cond
    [(measured? el) 0]
    [else
     (define shown (rows-shown el))
     (define-values (top _shift) (place el))
     (if (pair? shown) (placed-row-index (car shown)) top)]))
;; How many rows fit whole from the first in view on: a page.
(define (rows-in-view el)
  (cond
    [(measured? el) (n-rows el)]
    [else
     (define-values (top _shift) (place el))
     (whole-rows top (n-rows el) (height-of el) (max 0 (- (rect-h (element-bounds el)) (header-h el))))]))
(define (list-view-visible-rows el) (rows-in-view el))
;; The selected row's index. It is remembered with its key (#f: no row has the key) and checked against the
;; row now there, so a change of the data that moved it (changed!) costs nothing, and only a key that is new
;; is looked up.
(define (selected-index el)
  (define k (property el 'selected))
  (define rs (list-view-rows el))
  (define at (hash-ref (element-data el) 'selected-at #f))
  (cond
    [(not k) #f]
    [(and at (equal? (car at) k) (not (cdr at))) #f]      ; known to be no row's key
    [(and at (equal? (car at) k) (< (cdr at) (rows-count rs)) (equal? (source-row-key (rows-ref rs (cdr at))) k)) (cdr at)]
    [else
     (define i (rows-index rs k))
     (hash-set! (element-data el) 'selected-at (cons k i))
     i]))

;; Row i's rectangle in the element's coordinates (start-relative along a horizontal strip).
(define (row-rect el i)
  (define b (element-bounds el))
  (define ex (extents el))
  (cond
    [(horizontal? el) (let ([e (vector-ref ex i)]) (rect (car e) 0 (cdr e) (rect-h b)))]
    [ex (let ([e (vector-ref ex i)]) (rect 0 (car e) (rect-w b) (cdr e)))]
    [else
     (define-values (top shift) (place el))
     (define height (height-of el))
     (define from-top                     ; the heights between, for a row that may be out of view
       (if (< i top)
           (- (for/sum ([j (in-range i top)]) (height j)))
           (for/sum ([j (in-range top i)]) (height j))))
     (rect 0 (+ (header-h el) (- from-top (exact-round shift))) (rect-w b) (height i))]))
;; The rows that show, each (cons index rectangle).
(define (shown-rects el)
  (cond
    [(measured? el) (for/list ([i (in-range (n-rows el))]) (cons i (row-rect el i)))]
    [else
     (define w (rect-w (element-bounds el))) (define y0 (header-h el))
     (for/list ([p (in-list (rows-shown el))])
       (cons (placed-row-index p) (rect 0 (+ y0 (placed-row-y p)) w (placed-row-height p))))]))

(define (list-view-row-rect el i) (row-rect el i))

(define (row-at el x y)
  (define ex (extents el))
  (define w (rect-w (element-bounds el)))
  (cond
    [(horizontal? el)
     (define x* (if (eq? (property el 'direction) 'rtl) (- w x) x))
     (for/first ([e (in-vector ex)] [i (in-naturals)] #:when (<= (car e) x* (+ (car e) (cdr e)))) i)]
    [ex (for/first ([e (in-vector ex)] [i (in-naturals)] #:when (and (<= (car e) y) (< y (+ (car e) (cdr e))))) i)]
    [(< y (header-h el)) #f]
    [else (for/first ([s (in-list (shown-rects el))] #:when (< -1 (- y (rect-y (cdr s))) (rect-h (cdr s)))) (car s))]))

;; ---- state changes ------------------------------------------------------------------------------

;; Moves the list: (cons 'by pixels); (list 'show i key), as little as shows the whole of the row that is i now; or
;; (cons 'at f), f of the way from the start to the end. What a wheel has still to go is let go of.
(define (move! el m)
  (hash-remove! (element-data el) 'glide)
  (cond
    [(measured? el) (void)]
    [(content-height? el)
     ;; one that says where to be, whatever came before, leaves nothing of that to do
     (hash-update! (element-data el) 'moves (lambda (ms) (if (eq? (car m) 'at) (list m) (append ms (list m)))) '())
     (invalidate! el (shown-changed el))]
    [else
     (define-values (top shift) (place el))
     (define-values (t s) (moved el m top shift (height-of el) (rows-room el)))
     (keep-place! el t s)
     (unless (and (= t top) (= (exact-round s) (exact-round shift))) (invalidate! el (shown-changed el)))]))
;; A notch of a wheel is gone over a while: 'glide is (cons to gone), the pixels asked for since the list last stood still and
;; those it has moved by. Each frame's layout moves it on (glide-on!). A notch the other way turns from where the list is.
(define (glide! el by)
  (define data (element-data el))
  (define now (hash-ref data 'glide #f))
  (define gone (if now (cdr now) 0))
  (define left (if now (- (car now) gone) 0))
  (define left* (if (negative? (* left by)) 0 left))
  (when (zero? left*) (motion-value! el 'scroll gone))
  (hash-set! data 'glide (cons (+ gone left* by) gone))
  (invalidate! el '(arrange)))
(define (glide-on! el)
  (define data (element-data el))
  (define now (hash-ref data 'glide #f))
  (when (and now (element-frame-time el))
    (define to (car now))
    (define at (motion-value el 'scroll to #:affects '(arrange)))
    (define by (- at (cdr now)))
    (if (= at to) (hash-remove! data 'glide) (hash-set! data 'glide (cons to at)))
    (unless (zero? by)
      (cond
        [(content-height? el) (hash-update! data 'moves (lambda (ms) (append ms (list (cons 'by by)))) '())]
        [else
         (define-values (top shift) (place el))
         (define-values (t s) (moved el (cons 'by by) top shift (height-of el) (rows-room el)))
         (keep-place! el t s)
         ;; other rows came under the pointer
         (define pointer (hash-ref data 'pointer #f))
         (when (and pointer (hash-ref data 'hover #f)) (hash-set! data 'hover (row-under el (car pointer) (cdr pointer))))])
      (invalidate! el '(paint accessibility)))))
;; Where a move from a place leads.
(define (moved el m top shift height room)
  (define rs (list-view-rows el))
  (define n (rows-count rs))
  (case (car m)
    [(by) (settle top (+ shift (cdr m)) n height room)]
    [(at) (settle-at (cdr m) n height room)]
    [else
     (define i (cadr m)) (define key (caddr m))
     (define now (if (and (< i n) (equal? (source-row-key (rows-ref rs i)) key)) i (rows-index rs key)))
     (define-values (t s) (settle top shift n height room))
     (if now (settle-to-show now t s n height room) (values t s))]))
;; After the rows changed: no further than there is to scroll.
(define (keep-scroll! el)
  (unless (or (measured? el) (content-height? el)) (call-with-values (lambda () (place el)) (lambda (t s) (keep-place! el t s)))))

;; ---- the scroll bar (rally #312) ---------------------------------------------------------------------------
;;
;; Down the end edge, below the headings, when not every row is in view. It is drawn in the margin that a row's text
;; keeps from the edge, so it takes no room from the rows, and none are laid out again when it comes and goes. It counts
;; rows (rows-seen), so it needs the height of none but those in view.
(define bar-width 8)
(define (bar-track el) (max 0 (- (rect-h (element-bounds el)) (header-h el))))
(define (seen el)
  (cond
    [(measured? el) #f]
    [else
     (define-values (top shift) (place el))
     (rows-seen top (exact-round shift) (n-rows el) (height-of el) (bar-track el))]))
(define (bar-of el)
  (scroll-bar 'vertical
              (lambda () (bar-track el))
              (lambda ()
                (define s (seen el))
                (and s (scroll-thumb (bar-track el) (cdr s) (n-rows el) (or (scroll-bar-dragged el) (car s)))))
              (lambda (f) (move! el (cons 'at f)))
              ;; a page keeps a row of what was in view
              (lambda (way)
                (define s (seen el))
                (when (and s (not (= (car s) (if (< way 0) 0 1))))
                  (move! el (cons 'by (* way (max (row-h el) (- (bar-track el) (row-h el))))))
                  (when (content-height? el) 'later)))))
(define (on-bar? el x y)
  (and (>= y (header-h el))
       (if (eq? (property el 'direction) 'rtl) (< x scroll-bar-reach) (>= x (- (rect-w (element-bounds el)) scroll-bar-reach)))
       (seen el)
       #t))
(define (paint-bar el g w)
  (define at ((scroll-bar-place (bar-of el))))
  (when at
    (draw-scroll-thumb! g el (if (eq? (property el 'direction) 'rtl) 2 (- w bar-width -2)) (+ (header-h el) (car at) 2) 4 (- (cdr at) 4)
                        (look-ref (element-look el) 'foreground))))

;; What a change of the rows in view, or of which is selected, asks for: a list whose rows are elements
;; (#:row) has them made and placed by its layout.
(define (shown-changed el) (if (property el 'row) '(measure paint accessibility) '(paint accessibility)))
(define (scroll-to-index! el i) (move! el (list 'show i (key-at el i))))
(define (list-view-scroll-to! el key)
  (define i (rows-index (list-view-rows el) key))
  (when i (scroll-to-index! el i)))

;; ---- choosing several rows (rally #218) -------------------------------------------------------------------
;;   #:selection 'one (the default) or 'many
;;   #:selected stays the key of the current row: the one the keyboard moves and assistive technology calls active
;;   #:selected-keys, with 'many: an immutable set of keys, the rows chosen; #:on-select-keys hears the new set
;; A click chooses one row and is the anchor; the shortcut modifier with a click adds or takes away a row; Shift with
;; a click or a key that moves chooses from the anchor to the row; the shortcut modifier with A chooses every row
;; that can be chosen; Space adds or takes away the current row. A row's "selected" (how it is drawn, what #:row's
;; function and assistive technology are told) is: in the set, with 'many; the current row, with 'one.
(define (many? el) (and (eq? (property el 'selection) 'many) (not (measured? el))))
(define (selected-row? el i key sel) (if (many? el) (set-member? (property el 'selected-keys) key) (eqv? i sel)))
(define (shortcut-mod) (if (eq? (current-key-os) 'macosx) 'meta 'control))
(define (set-keys! el keys)
  (unless (equal? keys (property el 'selected-keys))
    (set-uncontrolled! el 'selected-keys keys)
    (invalidate! el (shown-changed el))
    (run-callback! el 'on-select-keys keys)))
(define (key-at el i) (source-row-key (rows-ref (list-view-rows el) i)))
(define (can-choose? el i) (and (enabled-row? el i) (not (sep? el i))))
;; The row is the current one and the only one chosen, and the anchor of a range to come.
(define (choose-only! el i)
  (when (can-choose? el i)
    (hash-set! (element-data el) 'anchor (key-at el i))
    (set-keys! el (set (key-at el i)))))
;; The row joins the chosen or leaves them, and is the anchor.
(define (choose-toggle! el i)
  (when (can-choose? el i)
    (define key (key-at el i)) (define keys (property el 'selected-keys))
    (hash-set! (element-data el) 'anchor key)
    (set-keys! el (if (set-member? keys key) (set-remove keys key) (set-add keys key)))))
;; The rows from one to another, both among them, are the chosen. 'chosen-range in the element's data remembers which
;; rows, by their places, the last such set was made of. While those rows and that set are still the list's, the next
;; set is made from it by the rows that join and leave, so that Shift with an arrow costs one row however many are
;; chosen (rally #328).
(define (choose-between! el one other)
  (define lo (min one other)) (define hi (add1 (max one other)))
  (define rs (list-view-rows el)) (define s (src el))
  (define (add keys from to)
    (for*/fold ([keys keys]) ([j (in-range from to)] [r (in-value (rows-ref rs j))] [it (in-value (source-row-item r))]
                              #:when (and (source-enabled? s it) (not (source-separator? s it))))
      (set-add keys (source-row-key r))))
  (define (take-away keys from to) (for/fold ([keys keys]) ([j (in-range from to)]) (set-remove keys (source-row-key (rows-ref rs j)))))
  (define was (hash-ref (element-data el) 'chosen-range #f))
  (define keys
    (cond
      [(and was (eq? (chosen-range-rows was) rs) (eq? (chosen-range-keys was) (property el 'selected-keys))
            (< lo (chosen-range-hi was)) (< (chosen-range-lo was) hi))      ; they share a row
       (define lo0 (chosen-range-lo was)) (define hi0 (chosen-range-hi was))
       (add (add (take-away (take-away (chosen-range-keys was) lo0 lo) hi hi0) lo lo0) hi0 hi)]
      [else (add (set) lo hi)]))
  (hash-set! (element-data el) 'chosen-range (chosen-range rs keys lo hi))
  (set-keys! el keys))
(struct chosen-range (rows keys lo hi))   ; from lo up to but not hi
;; Chooses the rows from the anchor to row i.
;; (With no anchor yet, or one whose row has gone, the range is from the current row.)
(define (choose-to! el i)
  (define anchor (or (let ([k (hash-ref (element-data el) 'anchor #f)]) (and k (rows-index (list-view-rows el) k)))
                     (let ([sel (selected-index el)])
                       (when sel (hash-set! (element-data el) 'anchor (key-at el sel)))
                       sel)))
  (cond
    [(not anchor) (choose-only! el i)]
    [else
     (choose-between! el anchor i)]))
(define (choose-all! el)
  (define n (n-rows el))
  (if (zero? n) (set-keys! el (set)) (choose-between! el 0 (sub1 n))))

(define (select-index! el i #:choose [choose 'only])
  (when (many? el)
    (define n (n-rows el))
    (when (positive? n)
      (define i* (max 0 (min (sub1 n) i)))
      (case choose [(only) (choose-only! el i*)] [(toggle) (choose-toggle! el i*)] [(to) (choose-to! el i*)] [else (void)])))
  (make-current! el i))
(define (make-current! el i)
  (define n (n-rows el))
  (when (positive? n)
    (define i* (max 0 (min (sub1 n) i)))
    (when (enabled-row? el i*)
      (define r (rows-ref (list-view-rows el) i*))
      (scroll-to-index! el i*)
      (unless (equal? (source-row-key r) (property el 'selected))
        (set-uncontrolled! el 'selected (source-row-key r))
        (invalidate! el (shown-changed el))
        (run-callback! el 'on-select (source-row-item r))))))

;; Selects the row with key, as a click would, and brings it into view; #f when no showing row has it
;; (a branch above it is closed, say) or it cannot be selected.
(define (list-view-select! el key)
  (define i (rows-index (list-view-rows el) key))
  (and i (enabled-row? el i) (begin (select-index! el i) #t)))

(define (list-view-expand! el key open?)
  (define ex (property el 'expanded))
  (unless (eq? (and (hash-ref ex key #f) #t) open?)
    (define rs (list-view-rows el))
    (define i (rows-index rs key))
    (define sel (selected-index el))
    (when (and (not open?) i sel (> sel i) (descends? rs sel i))
      (set-uncontrolled! el 'selected key))
    (set-uncontrolled! el 'expanded (if open? (hash-set ex key #t) (hash-remove ex key)))
    (invalidate! el '(measure paint accessibility))
    (keep-scroll! el)
    (when i (run-callback! el 'on-expand (source-row-item (rows-ref rs i)) open?))))

(define (descends? rs i ancestor)
  (let loop ([p (rows-parent-index rs i)]) (and p (or (= p ancestor) (loop (rows-parent-index rs p))))))

(define (activate! el i)
  (when (and i (enabled-row? el i))
    (run-callback! el 'on-activate (source-row-item (rows-ref (list-view-rows el) i)))))

(define (toggle! el i)
  (define r (rows-ref (list-view-rows el) i))
  (unless (eq? (source-row-kind r) 'leaf) (list-view-expand! el (source-row-key r) (eq? (source-row-kind r) 'collapsed))))

;; Whether rows from to end have a column of icons before their labels: one has an icon, or a check mark's place (a
;; checked menu item shows the mark there, an unchecked one keeps the room). Every one of them is then set in by it,
;; which the list's own width reckons with too.
(define (icon-column? el from end)
  (define rs (list-view-rows el)) (define s (src el))
  (for/or ([i (in-range from end)])
    (define it (source-row-item (rows-ref rs i)))
    (and (or (source-icon s it) (source-checked s it)) #t)))

;; ---- the selection's mark (rally #275) -----------------------------------------------------------------
;; Where the mark is, in rows: the selected row, sel, or a place between rows on its way there from the one that was selected. It moves when
;; another row is selected, not when the rows' data changed around the same one.
(define (mark-place el sel)
  (define data (element-data el))
  (define key (property el 'selected))
  (cond
    [(or (not sel) (many? el) (not (element-frame-time el))) (hash-remove! data 'marked) sel]
    [else
     (define was (hash-ref data 'marked #f))     ; (cons key row)
     (hash-set! data 'marked (cons key sel))
     (unless (and was (or (equal? (cdr was) sel) (not (equal? (car was) key)))) (motion-value! el 'place sel))
     (motion-value el 'place sel #:part 'indicator)]))
;; The rectangle at a place between rows, from the rows that show; #f when it is among others.
(define (rect-between shown at)
  (define i (exact-floor at)) (define part (- at i))
  (define (of j) (let ([s (assv j shown)]) (and s (cdr s))))
  (define a (of i)) (define b (of (add1 i)))
  (define (mix x y) (+ x (* part (- y x))))
  (cond
    [(and a (zero? part)) a]
    [(and a b) (rect (mix (rect-x a) (rect-x b)) (mix (rect-y a) (rect-y b)) (mix (rect-w a) (rect-w b)) (mix (rect-h a) (rect-h b)))]
    [else #f]))

;; ---- painting -----------------------------------------------------------------------------------

(define (looks-of el)
  (hasheq 'look (element-look el) 'selected (element-look el 'selected) 'hover (element-look el 'hover)
          'selected-hover (element-look el 'selected-hover) 'indicator (element-look el 'indicator) 'selected-view (element-look el 'selected-view)
          'expander (element-look el 'expander) 'detail (element-look el 'detail)
          'disabled (element-look el 'disabled)))

(define (paint el g w h)
  (define looks (looks-of el))
  (define look (hash-ref looks 'look))
  (define font (look-ref look 'font))
  (define inset (look-ref look 'padding-x))
  (define rs (list-view-rows el))
  (define s (src el))
  (define bg (look-ref look 'background))
  (define radius (look-ref look 'radius 0))
  (when bg (if (> radius 0) (fill-rounded-rect! g bg 0 0 w h radius) (fill-rect! g bg 0 0 w h)))
  (define h? (horizontal? el))
  (define direction (property el 'direction))
  (define rtl? (eq? direction 'rtl))
  (define tree? (eq? (list-view-role el) 'tree))
  (define sel (selected-index el)) (define hover (hash-ref (element-data el) 'hover #f))
  (define focused (and (focused? el) (not (menu? el))))
  (define shown (shown-rects el))
  (define top (if (pair? shown) (car (first shown)) 0))
  (define end (if (pair? shown) (add1 (car (last shown))) 0))
  (define icons? (icon-column? el top end))
  ;; the keys of the first rows in view, noted as each row is read to be painted: see list-view-rows
  (define first-keys (make-vector (max 0 (min 6 (- end top))) #f))
  (define mark (mark-place el sel))
  (define (paint-mark rx ry rw rh)
    (define (bar! x y w h) (draw-look! g x y w h (hash-ref looks 'indicator) (fill-ground 1.5)))
    (define bw (max 0 (- rw (* 2 gap))))
    (define end (floor (/ rh 4)))
    (if h?
        (bar! (+ rx (floor (/ (- rw bw) 2))) (- rh 4) bw 3)
        (bar! (if rtl? (- w 7) 4) (+ ry end) 3 (- rh (* 2 end)))))
  ;; how much the ring of a row at y, h high, gives way at its top and its bottom to the line that is drawn round the list last (rally #423)
  (define edge (if (and (not h?) (look-ref look 'border)) 1 0))
  (define (edges-at y row-h) (values (if (<= 0 y edge) edge 0) (if (<= (- h edge) (+ y row-h) h) edge 0)))
  (define (ringed? i) (and (eqv? i sel) focused (not (heading-on el))))
  (define (paint-row i rr)
    (define r (rows-ref rs i)) (define it (source-row-item r))
    (define-values (rx ry rw rh)
      (values (if (and h? rtl?) (- w (rect-x rr) (rect-w rr)) (rect-x rr)) (rect-y rr) (rect-w rr) (rect-h rr)))
    (when (<= ry h)
      (cond
        [(source-separator? s it)
         (define line (look-ref look 'border))
         (when line
           (if h? (fill-rect! g line (+ rx (quotient rw 2)) (+ ry 6) 1 (- rh 12))
               (fill-rect! g line menu-pad (+ ry (quotient rh 2)) (- w (* 2 menu-pad)) 1)))]
        [else
         (define on? (source-enabled? s it))
         (define sel? (selected-row? el i (source-row-key r) sel)) (define current? (eqv? i sel))
         (define hov? (and on? (eqv? i hover) (not (menu? el))))
         (define rl (hash-ref looks (cond [(not on?) 'disabled] [(and sel? (property el 'row)) 'selected-view]
                                          [(and sel? hov?) 'selected-hover] [sel? 'selected] [hov? 'hover] [else 'look])))
         (define dim? (and on? (source-dimmed? s it)))
         (when (or (not on?) sel? hov?)
           ;; under a focus ring the ground is a pixel smaller, so that the ring shows round one of its own colour
           (define ringed (if (and sel? (not h?) (ringed? i)) 1 0))
           (draw-look! g (+ rx (if h? 0 4) ringed) (+ ry (if h? 4 2) ringed) (- rw (if h? 0 8) (* 2 ringed)) (- rh (if h? 8 4) (* 2 ringed))
                       rl (fill-ground (look-ref rl 'radius radius))))
         (when (and sel? (or (not current?) (eqv? mark sel))) (paint-mark rx ry rw rh))
         (define row-ink (look-ref rl 'foreground (look-ref look 'foreground)))
         (define ink (if dim? (look-ref (hash-ref looks 'disabled) 'foreground row-ink) row-ink))
         (define rfont (look-ref rl 'font font))
         (define label (source-label s it))
         (define ic (or (source-icon s it) (and (eq? (source-checked s it) 'on) 'checkmark)))
         (cond
           [h?
            (define-values (lw lh) (text-size label rfont))
            (define content (+ (exact-ceiling lw) (if ic (+ icon-size gap) 0)))
            (define cx (+ rx (floor (/ (- rw content) 2))))
            (define-values (ix lx) (if rtl? (values (- (+ cx content) icon-size) cx)
                                       (values cx (+ cx (if ic (+ icon-size gap) 0)))))
            (when (and ic (icon-name? ic)) (draw-icon! g ic ix (floor (/ (- rh icon-size) 2)) icon-size ink #:direction direction))
            (draw-label! g label lx (floor (/ (- rh lh) 2)) rfont ink)]
           [else
            (define (x-of x width) (if rtl? (- w x width) x))
            (define x0 (+ inset (* indent (source-row-depth r))))
            (define x1
              (cond
                [tree?
                 (unless (eq? (source-row-kind r) 'leaf)
                   (draw-icon! g (if (eq? (source-row-kind r) 'expanded) 'chevron-down 'chevron-right)
                               (x-of x0 chevron) (+ ry (quotient (- rh chevron) 2)) chevron
                               (if sel? ink (look-ref (hash-ref looks 'expander) 'foreground ink)) #:direction direction))
                 (+ x0 chevron gap)]
                [else x0]))
            (cond [(property el 'row) (void)]    ; the row's element shows the item, from here to the end
                  [else
            (define x2
              (cond [icons?
                     (when (and ic (icon-name? ic))
                       (draw-icon! g ic (x-of x1 icon-size) (+ ry (quotient (- rh icon-size) 2)) icon-size ink #:direction direction))
                     (+ x1 icon-size gap)]
                    [else x1]))
            (define spans (and (columns el) (column-spans el w)))
            (define detail (and (not spans) (source-detail s it)))
            (define dw (if detail (let-values ([(dw dh) (text-size detail rfont)]) (+ (exact-ceiling dw) 24)) 0))
            (define label-end (if spans (+ (car (car spans)) (cdr (car spans)) (- gap)) (- w inset dw)))
            (define shown (fit-text label (max 0 (- label-end x2)) rfont))
            (define-values (tw th) (text-size shown rfont))
            (define in (if spans (aligned (car (columns el)) (- label-end x2) tw) 0))
            (define lx (x-of (+ x2 in) tw)) (define ly (+ ry (floor (/ (- rh th) 2))))
            (draw-label! g shown lx ly rfont ink)
            (define mark (and (property el 'show-mnemonics) (source-mnemonic s it)))
            (when (and mark (< mark (string-length label)) (equal? shown label)) (draw-label-mark! g label mark lx ly rfont ink))
            (when spans
              (define cell-ink (if (or sel? dim? (not on?)) ink (look-ref (hash-ref looks 'detail) 'foreground ink)))
              (for ([c (in-list (source-cells s it))] [span (in-list (cdr spans))] [column (in-list (cdr (columns el)))])
                (define cs (fit-text c (max 0 (- (cdr span) gap)) rfont))
                (define-values (cw ch) (text-size cs rfont))
                (draw-label! g cs (x-of (+ (car span) (aligned column (- (cdr span) gap) cw)) cw) (+ ry (floor (/ (- rh ch) 2))) rfont cell-ink)))
            (when detail
              (define-values (sw sh) (text-size detail rfont))
              (draw-label! g detail (x-of (- w inset sw) sw) (+ ry (floor (/ (- rh sh) 2))) rfont
                          (if (and on? (not sel?)) (look-ref (hash-ref looks 'detail) 'foreground ink) ink)))])])
         (when (ringed? i)
           (if h?
               (draw-ring! g el (+ rx 1) 5 (- rw 2) (- rh 10) look)
               (let-values ([(above below) (edges-at ry rh)])
                 (draw-ring! g el 5 (+ ry 3 above) (- w 10) (- rh 6 above below) (hash-set look 'radius (look-ref rl 'radius radius))))))]))
    (when (< (- i top) (vector-length first-keys)) (vector-set! first-keys (- i top) (source-row-key r))))
  (define (paint-rows)
    (for ([s (in-list shown)]) (paint-row (car s) (cdr s)))
    ;; on its way from one row to another
    (define between (and mark (not (eqv? mark sel)) (rect-between shown mark)))
    (when between
      (define x (rect-x between)) (define width (rect-w between))
      (paint-mark (if (and h? rtl?) (- w x width) x) (rect-y between) width (rect-h between))))
  ;; a first row that shows in part is cut at the headings (the list's own bounds cut the last)
  (if (positive? (header-h el))
      (call-with-clip g 0 (header-h el) w (max 0 (- h (header-h el))) paint-rows)
      (paint-rows))
  (paint-bar el g w)
  ;; (keys of the first rows in view . (selected key . its offset) or #f)
  (hash-set! (element-data el) 'in-view
             (cons (vector->list first-keys)
                   (and sel (<= top sel) (< sel end) (cons (property el 'selected) (- sel top)))))
  (when (positive? (header-h el))
    (define hl (hash-ref looks 'detail))
    (define hh (header-h el))
    (define (x-of x width) (if rtl? (- w x width) x))
    (define now (property el 'sorted))
    (define ink (look-ref hl 'foreground (look-ref look 'foreground)))
    (for ([c (in-list (columns el))] [span (in-list (column-spans el w))] [i (in-naturals)])
      ;; the sorted column's heading has a mark after it: up for ascending
      (define mark (and now (eqv? (car now) i) (if (eq? (cdr now) 'ascending) 'chevron-up 'chevron-down)))
      (define mark-w (if mark (+ chevron 4) 0))
      (define t (fit-text (car c) (max 0 (- (cdr span) gap mark-w)) font))
      (define-values (cw ch) (text-size t font))
      (define x (+ (car span) (aligned c (- (cdr span) gap) (+ cw mark-w))))
      (draw-label! g t (x-of x cw) (floor (/ (- hh ch) 2)) font ink)
      (when mark
        (draw-icon! g mark (x-of (+ x cw 4) chevron) (floor (/ (- hh chevron) 2)) chevron ink))
      (when (and focused (eqv? i (heading-on el)))
        (draw-ring! g el (- (x-of (car span) (cdr span)) 4) 4 (- (cdr span) 2) (- hh 8) look)))
    (define line (look-ref look 'border #f))
    (when line (fill-rect! g line 0 (- hh 1) w 1)))
  (define nothing (and (zero? (rows-count rs))
                       (or (and (rows-arriving? rs) (property el 'empty-while-arriving)) (property el 'empty))))
  (when nothing
    (define t (fit-text nothing (max 0 (- w (* 2 inset))) font))
    (define-values (ew eh) (text-size t font))
    (draw-label! g t (if rtl? (- w inset ew) inset) (+ (header-h el) (floor (/ (- (row-h el) eh) 2))) font
                (look-ref (hash-ref looks 'detail) 'foreground (look-ref look 'foreground))))
  (when (and (look-ref look 'border) (not h?))
    (if (> radius 0)
        (stroke-rounded-rect! g (look-ref look 'border) 1 0.5 0.5 (- w 1) (- h 1) radius)
        (stroke-rect! g (look-ref look 'border) 1 0.5 0.5 (- w 1) (- h 1))))
  (when (and (look-ref look 'border) h?)
    (fill-rect! g (look-ref look 'border) 0 (- h 1) w 1)))

;; ---- events -------------------------------------------------------------------------------------

(define (on-chevron? el i x)
  (define inset (inset-of el))
  (define r (rows-ref (list-view-rows el) i))
  (define x0 (+ inset (* indent (source-row-depth r))))
  (define w (rect-w (element-bounds el)))
  (define sx (if (eq? (property el 'direction) 'rtl) (- w x) x))
  (and (eq? (list-view-role el) 'tree) (not (eq? (source-row-kind r) 'leaf))
       (<= (- x0 4) sx (+ x0 chevron 4))))

(define (on-key el e)
  (define rs (list-view-rows el))
  (define sel (selected-index el))
  (define role (list-view-role el))
  (define rtl? (eq? (property el 'direction) 'rtl))
  (define k (let ([k (key-event-key e)]) (if rtl? (case k [(left) 'right] [(right) 'left] [else k]) k)))
  (define n (rows-count rs))
  (define (enabled? i) (enabled-row? el i))
  (define mods (key-event-mods e))
  ;; Shift with a key that moves chooses from the anchor, in a list of several
  (define (go! i) (select-index! el i #:choose (if (equal? mods '(shift)) 'to 'only)))
  (define first-row (for/first ([i (in-range n)] #:when (enabled? i)) i))
  (cond
    [(and (heading-on el) (heading-key! el k mods)) #t]
    ;; Up from the first row goes to the headings, when they can be pressed: the sorted one, or the first
    [(and (eq? k 'up) (null? mods) (property el 'on-sort) (pair? (titled-columns el)) (positive? (header-h el))
          (or (not sel) (eqv? sel first-row)))
     (define now (property el 'sorted))
     (set-heading! el (if (and now (memv (car now) (titled-columns el))) (car now) (car (titled-columns el))))
     #t]
    ;; several rows: Shift with a key that moves chooses from the anchor; the shortcut modifier with A, all; Space
    ;; adds or takes away the current row
    [(and (many? el) (equal? mods '(shift))
          (roving-behavior el (struct-copy key-event e [mods '()]) #:count n #:current sel #:select! go!
                           #:enabled? enabled? #:page (rows-in-view el)))
     #t]
    [(and (many? el) (equal? mods (list (shortcut-mod))) (memv k '(#\a #\A))) (choose-all! el) #t]
    [(and (many? el) (null? mods) (memv k '(#\space space)))
     ;; unless it is a space in a word that is being typed to find a row
     (unless (type-ahead-behavior el e #:count n #:current sel #:select! go! #:enabled? enabled?
                                  #:label (lambda (i) (source-label (src el) (source-row-item (rows-ref rs i)))))
       (when sel (choose-toggle! el sel)))
     #t]
    [(roving-behavior el e #:count n #:current sel #:select! go! #:axis (if (horizontal? el) 'horizontal 'vertical)
                      #:enabled? enabled? #:wrap? (memq role '(menu tab-list)) #:page (and (not (measured? el)) (rows-in-view el)))
     #t]
    [(and (eq? role 'tree) (eq? k 'right))
     (when sel
       (case (source-row-kind (rows-ref rs sel))
         [(collapsed) (toggle! el sel)]
         [(expanded) (go! (add1 sel))]))
     #t]
    [(and (eq? role 'tree) (eq? k 'left))
     (when sel
       (cond [(eq? (source-row-kind (rows-ref rs sel)) 'expanded) (toggle! el sel)]
             [(rows-parent-index rs sel) => go!]))
     #t]
    [(eq? k 'enter) (activate! el sel) #t]
    [(and (eqv? k #\space) (eq? role 'menu)) (activate! el sel) #t]
    [else (type-ahead-behavior el e #:count n #:current sel #:select! go! #:enabled? enabled?
                               #:label (lambda (i) (source-label (src el) (source-row-item (rows-ref rs i)))))]))

;; Whether a pointer event that climbed to the list is on a control in a row's element (#:row): a button or a
;; field there takes its own presses, which then neither select nor activate the row.
(define (on-row-control? el e) (control-at? el (event-x e) (event-y e)))
(define (control-at? el x y)
  (define r (and (pair? (element-children el)) (element-root-of el)))
  (define b (element-absolute-bounds el))
  (define target (and r (root-hit r (+ (rect-x b) x) (+ (rect-y b) y))))
  (and target (not (eq? target el))
       (for/or ([t (in-list (cons target (element-ancestors target)))] #:break (eq? t el)) (element-focusable? t))))

;; ---- dragging a row, and dropping before, on or after one (rally #247) -------------------------------------
;;
;;   #:drag-row (item -> drag or #f)    what the row a press began on drags, once the press moves (drag.rkt)
;;   #:drop-row (row-drop #:over (e item place -> 'move, 'copy or #f) #:on-drop (e action item place -> any))
;;       place: 'before, 'on or 'after the row of item, among that row's siblings. The top quarter of a row
;;       asks 'before, the bottom quarter 'after, between them 'on; what over refuses, the list asks the next
;;       best of, so a list that only reorders refuses 'on and a tree of folders the others. Below the last row
;;       is 'after the last; an empty list is 'on with an item of #f. (drop-places has a tree's two rules.)
;; The list draws a line between rows, or a frame round one, where the drop would go, and a closed branch a
;; drag rests on opens. 'drop-at in the element's data: (list row-or-#f place mark-row), while a drag is over it.

(struct row-drop (over on-drop))
(define (make-row-drop #:over over #:on-drop on-drop) (row-drop over on-drop))
(define spring-open-ms 600)

(define (list-view-row-at el x y) (row-at el x y))

(define (drag-at el x y)
  (define make (property el 'drag-row))
  (define i (and make (row-under el x y)))
  ;; (a row's element kept for the press, place-row-views!, is let go by the event that ends the press for the list)
  (and i (enabled-row? el i) (not (on-chevron? el i x)) (not (control-at? el x y))
       (invoke-callback #:default #f make (source-row-item (rows-ref (list-view-rows el) i)))))

;; The places to ask about for a drop at (x, y), the likeliest first: each (list row place mark-row), the row
;; and place the application hears and the row the mark is drawn at.
;; In a tree a place is among a row's siblings, so two places need a rule of their own:
;;   after an open branch that has rows under it: the line there is above its first child, and that is what is
;;     asked, 'before the first child;
;;   after the last row of a branch: the line could be in the branch or after one of the branches it ends, and
;;     how far left the pointer is says which, a step of the indent for each level. So what is under the last
;;     open branch of a tree can still be given a place after it.
(define (drop-places el x y)
  (define rs (list-view-rows el))
  (define n (rows-count rs))
  (define i (row-at el x y))
  (define (depth j) (source-row-depth (rows-ref rs j)))
  (define (after j)
    (define below (and (< (add1 j) n) (depth (add1 j))))
    (cond
      [(and below (> below (depth j))) (list (add1 j) 'before (add1 j))]
      [else
       (define w (rect-w (element-bounds el)))
       (define sx (if (eq? (property el 'direction) 'rtl) (- w x) x))
       (define asked (max 0 (quotient (exact-floor (max 0 (- sx (inset-of el)))) indent)))
       (define level (max (or below 0) (min (depth j) asked)))
       (define row (for/fold ([r j]) ([_ (in-range (- (depth j) level))]) (or (rows-parent-index rs r) r)))
       (list row 'after j)]))
  (define (place j kind) (if (eq? kind 'after) (after j) (list j kind j)))
  (cond
    [(zero? n) (list (list #f 'on #f))]
    [(not i) (if (< y (header-h el)) (list (place 0 'before) (place 0 'on)) (list (place (sub1 n) 'after) (place (sub1 n) 'on)))]
    [else
     (define rr (row-rect el i))
     (define part (/ (- y (rect-y rr)) (max 1 (rect-h rr))))
     (for/list ([kind (in-list (cond [(< part 1/4) '(before on after)]
                                     [(> part 3/4) '(after on before)]
                                     [(< part 1/2) '(on before after)]
                                     [else '(on after before)]))])
       (place i kind))]))

;; Where a drop at e would go and how: (values (list row place mark-row) action), both #f when it is not taken.
(define (drop-at el e)
  (define over (row-drop-over (property el 'drop-row)))
  (define rs (list-view-rows el))
  (define (item-of j) (and j (source-row-item (rows-ref rs j))))
  (define taken
    (for/or ([at (in-list (drop-places el (drop-event-x e) (drop-event-y e)))])
      (define action (invoke-callback #:default #f over e (item-of (car at)) (cadr at)))
      (and action (cons at action))))
  (if taken (values (car taken) (cdr taken)) (values #f #f)))

(define (set-drop-at! el at)
  (unless (equal? at (hash-ref (element-data el) 'drop-at #f))
    (if at (hash-set! (element-data el) 'drop-at at) (hash-remove! (element-data el) 'drop-at))
    (invalidate! el '(paint))
    ;; a drag that rests on a closed branch opens it
    (define rs (list-view-rows el))
    (define resting (and at (car at) (eq? (cadr at) 'on)
                         (eq? (source-row-kind (rows-ref rs (car at))) 'collapsed)
                         (source-row-key (rows-ref rs (car at)))))
    (define was (hash-ref (element-data el) 'drop-rest #f))
    (cond
      [resting
       (hash-set! (element-data el) 'drop-rest resting)
       (element-wake! el spring-open-ms
                      (lambda (now)
                        (when (equal? (hash-ref (element-data el) 'drop-rest #f) resting)
                          (hash-remove! (element-data el) 'drop-rest)
                          (list-view-expand! el resting #t))))]
      [was (hash-remove! (element-data el) 'drop-rest) (element-wake! el 0 #f)])))

(define (drop-of el)
  (define d (property el 'drop-row))
  (and d
       (drop-target
        #:over (lambda (e)
                 (define-values (at action) (drop-at el e))
                 (set-drop-at! el at)
                 action)
        #:on-leave (lambda () (set-drop-at! el #f))
        #:on-drop (lambda (e action)
                    (define-values (at asked) (drop-at el e))
                    (set-drop-at! el #f)
                    (when at
                      (invoke-callback (row-drop-on-drop d) e action
                                       (and (car at) (source-row-item (rows-ref (list-view-rows el) (car at)))) (cadr at)))))))

;; The mark of where a drop would go, above the rows' own elements: a line between rows, from the row's indent, or a
;; frame round the row, cut below the headings.
(define (paint-drop-mark el g w h)
  (define at (element-datum el 'drop-at #f))
  (when at
    (define color (look-ref (element-look el 'indicator) 'background (look-ref (element-look el) 'foreground)))
    (define top (header-h el))
    (if (car at)
        (call-with-clip g 0 top w (max 0 (- h top)) (lambda () (mark-row el g w at color)))
        (stroke-rounded-rect! g color 2 3 3 (- w 6) (- h 6) 4))))
(define (mark-row el g w at color)
  (define rs (list-view-rows el))
  (cond
    [(and (< (car at) (rows-count rs)) (< (caddr at) (rows-count rs)))
     (define rr (row-rect el (caddr at)))
     (define x0 (+ 4 (* indent (source-row-depth (rows-ref rs (car at))))))
     (define line-w (max 0 (- w x0 4)))
     (define x (if (eq? (property el 'direction) 'rtl) 4 x0))
     (case (cadr at)
       [(on) (stroke-rounded-rect! g color 2 x (+ (rect-y rr) 1) line-w (- (rect-h rr) 2) 4)]
       [(before) (fill-rect! g color x (max (header-h el) (- (rect-y rr) 1)) line-w 2)]
       [else (fill-rect! g color x (- (+ (rect-y rr) (rect-h rr)) 1) line-w 2)])]
    [else (void)]))

(define (on-event el e)
  ;; a row's element that was kept for a press (place-row-views!) is asked for again once the press is over
  (when (and (hash-ref (element-data el) 'row-views-held #f) (memq (event-type e) '(pointer-up click pointer-move pointer-leave)))
    (hash-remove! (element-data el) 'row-views-held)
    (invalidate! el '(measure)))
  (and (not (and (memq (event-type e) '(pointer-down click)) (on-row-control? el e)))
       (on-own-event el e)))

;; The row under the pointer is now i.
(define (light! el i)
  (unless (eqv? i (hash-ref (element-data el) 'hover #f))
    (hash-set! (element-data el) 'hover i)
    (invalidate! el '(paint))))

(define (on-own-event el e)
  (when (memq (event-type e) '(pointer-down blur)) (set-heading! el #f))
  ;; a press that became a drag had no click to end it: what it kept (see pointer-down) is kept no longer
  (when (eq? (event-type e) 'pointer-down) (hash-remove! (element-data el) 'kept-press))
  (case (event-type e)
    [(key-down) (on-key el e)]
    [(select-all) (and (many? el) (begin (choose-all! el) #t))]     ; the Edit menu's, by way of #:edits
    [(wheel)
     (define by (* wheel-step (wheel-event-dy e)))
     (if (and (not (wheel-event-phase e)) (not (measured? el)) (motion-takes-time? el 'scroll))
         (glide! el by)
         (move! el (cons 'by by)))
     (when (hash-ref (element-data el) 'hover #f) (hover-at! el (event-x e) (event-y e)))      ; other rows came under it
     #t]
    [(pointer-down)
     (define i (row-at el (event-x e) (event-y e)))
     (define bar? (and (eq? (pointer-event-button e) 'left) (on-bar? el (event-x e) (event-y e))))
     (when bar? (scroll-bar-press! el (bar-of el) (- (event-y e) (header-h el))))
     (when (and i (not bar?) (not (menu? el)))
       (cond
         [(on-chevron? el i (event-x e)) (toggle! el i)]
         [(many? el)
          (define mods (pointer-event-mods e))
          (select-index! el i #:choose (cond [(memq 'shift mods) 'to]
                                             [(memq (shortcut-mod) mods) 'toggle]
                                             ;; a press on one of several chosen rows may be about to drag them all:
                                             ;; they stay chosen until the click
                                             [(set-member? (property el 'selected-keys) (key-at el i))
                                              (hash-set! (element-data el) 'kept-press (list (key-at el i)))
                                              'keep]
                                             [else 'only]))]
         [else (select-index! el i)]))
     #t]
    [(click)
     (define i (row-at el (event-x e) (event-y e)))
     ;; the click that ends a plain press on one of several chosen rows chooses that row alone
     (let ([kept (hash-ref (element-data el) 'kept-press #f)])
       (hash-remove! (element-data el) 'kept-press)
       (when (and kept i (many? el) (equal? (car kept) (key-at el i))) (choose-only! el i)))
     (cond
       [(not i) (let ([column (heading-at el (event-x e) (event-y e))]) (when column (sort-by! el column)))]
       [(memq (list-view-role el) '(menu list-box)) (activate! el i)]
       ;; #:activate-on 'click: one click activates (a sidebar of files, where a click opens one)
       [(eq? (property el 'activate-on) 'click)
        (when (and (= (pointer-event-clicks e) 1) (not (on-chevron? el i (event-x e)))) (activate! el i))]
       [(and (= (pointer-event-clicks e) 2) (not (on-chevron? el i (event-x e))))
        (when (eq? (list-view-role el) 'tree) (toggle! el i))
        (activate! el i)])
     #t]
    [(pointer-move)
     (define i (row-at el (event-x e) (event-y e)))
     (cond
       ;; a menu may hold its selection while the pointer is on its way to an open submenu: controls/menu.rkt
       ;; leaves a procedure under 'select-hold in the element's data, asked at each move with the row (or #f)
       ;; and the place; a true answer leaves the selection where it is. Not a property: it is no event of a
       ;; list, and a description (description-view.rkt) has nothing to say about it.
       [(menu? el) (unless (let ([hold (hash-ref (element-data el) 'select-hold #f)]) (and hold (hold i (event-x e) (event-y e))))
                     (when (enabled-row? el i) (select-index! el i)))]
       [(and (not (measured? el)) (scroll-bar-move! el (bar-of el) (- (event-y e) (header-h el)))) (void)]
       [else (hover-at! el (event-x e) (event-y e))])
     #f]
    [(pointer-up) (when (scroll-bar-release! el) (invalidate! el '(paint))) #f]
    [(pointer-leave) (light! el #f) #f]
    [else #f]))

;; The row that the pointer is on, for its look: none when it is on the scroll bar.
(define (row-under el x y) (and (not (on-bar? el x y)) (row-at el x y)))
;; The row under the pointer, and where that is: a layout that places rows of other heights finds the row there again.
(define (hover-at! el x y)
  (hash-set! (element-data el) 'pointer (cons x y))
  (light! el (row-under el x y)))

;; ---- rows as elements (#:row; rally #137) ------------------------------------------------------------
;;
;; With #:row, each row in view is an element, a child of the list, that (row item selected?) made. It is kept
;; under its row's key while the row is in view, its item is the same (equal?) and it is selected or not as it
;; was; otherwise the function is asked again. What it gives then replaces the element, and takes over what the person
;; was doing in it: the focus, the caret, what is typed (carry-state!, rally #308). When it gives inputs (element.rkt)
;; the element made before stays, and is brought up to date in what differs. A row that leaves the view lets its element go. The list still draws
;; the row's background, the selection's mark and a tree's chevron, and gives the element the room after them.
;; With #:row-height 'content that is the width; the height is the element's.
;; 'row-views in the element's data: key -> (vector item selected? element).

(define (row-view-of el key)
  (define kept (hash-ref (element-data el) 'row-views #f))
  (define v (and kept (hash-ref kept key #f)))
  (and v (vector-ref v 2)))

(define (pressed-within? view)
  (or (has-state? view 'pressed) (ormap pressed-within? (element-children view))))

(define (layout el c)
  (define s (constraints-clamp c (intrinsic el)))
  (when (and (eq? (property el 'selection) 'many) (measured? el))
    (raise-arguments-error 'list-view "#:selection 'many is for a list or a tree (no menu, tab strip or list box)"
                           "role" (list-view-role el)))
  (glide-on! el)
  (define make (property el 'row))
  (cond
    [make
     (when (measured? el)
       (raise-arguments-error 'list-view "#:row is for a list or a tree (no menu, tab strip or list box)"
                              "role" (list-view-role el)))
     (when (property el 'columns)
       (raise-arguments-error 'list-view "#:row and #:columns are not for one list: a row's element is the whole row"))
     ;; a selection the application sets asks for the rows again, as one the list sets does (shown-changed)
     (unless (hash-ref (element-data el) 'row-watch? #f)
       (hash-set! (element-data el) 'row-watch? #t)
       (watch-properties! el '(selected selected-keys) (lambda () (when (property el 'row) (invalidate! el '(measure))))))
     (place-row-views! el make (size-w s) (size-h s))]
    [(content-height? el) (raise-arguments-error 'list-view "#:row-height 'content is the height of a row's element, so it needs #:row")]
    [(pair? (element-children el)) (hash-remove! (element-data el) 'row-views) (set-children! el '())]
    [else (void)])
  s)

(define (place-row-views! el make w h)
  (define inset (inset-of el))
  (define rs (list-view-rows el))
  (define sel (selected-index el))
  (define kept (hash-ref (element-data el) 'row-views #f))
  (define tree? (eq? (list-view-role el) 'tree))
  (define rtl? (eq? (property el 'direction) 'rtl))
  (define r (element-root-of el))
  (define focused (and r (root-focused r)))
  (define heir #f)   ; the element made in place of the one that has the focus
  (define (replace! old new)
    (unless (eq? old new)
      (carry-state! old new (lambda (from to) (when (eq? from focused) (set! heir to)))))
    new)
  ;; the rows to ask for again whatever was kept: #t (all: another function), or indices (their items changed inside)
  (define stale (if (eq? (hash-ref (element-data el) 'row-views-by #f) make) (hash-ref (element-data el) 'row-views-stale '()) #t))
  (hash-set! (element-data el) 'row-views-by make)
  (hash-remove! (element-data el) 'row-views-stale)
  ;; the row's entry: its item, whether it was selected, and the element made for the two
  (define (entry-of i)
    (define r (rows-ref rs i))
    (define key (source-row-key r)) (define it (source-row-item r)) (define sel? (selected-row? el i key sel))
    (define old (and kept (hash-ref kept key #f)))
    (cond
      [(and old (not (or (eq? stale #t) (memv i stale))) (eq? (vector-ref old 1) sel?) (equal? (vector-ref old 0) it))
       old]
      ;; a press that began in the row is still down, and its element would be replaced: it stays, as it
      ;; is, until the release, so that the press that selected the row is also the click its content hears
      [(and old (not (element-inputs (vector-ref old 2))) (pressed-within? (vector-ref old 2)))
       (hash-set! (element-data el) 'row-views-held #t)
       old]
      [else
       (define made (make it sel?))
       (vector it sel?
               (cond [(element? made) (if old (replace! (vector-ref old 2) made) made)]
                     ;; inputs: the element made before is brought up to date in what differs, and stays
                     [(inputs? made) (if (and old (element-inputs (vector-ref old 2)))
                                         (update-element! (vector-ref old 2) made)
                                         (inputs->element made))]
                     [else (raise-arguments-error 'list-view "#:row did not give an element or inputs"
                                                  "item" it "it gave" made)]))]))
  (define entries (make-hasheqv))     ; row -> its entry, for this layout; two rows of one key are refused
  (define rows-of (make-hash))
  (define (entry! i)
    (hash-ref! entries i
               (lambda ()
                 (define key (source-row-key (rows-ref rs i)))
                 (when (hash-has-key? rows-of key)
                   (raise-arguments-error 'list-view "two rows have the same key" "key" key))
                 (hash-set! rows-of key i)
                 (entry-of i))))
  (define (view-of i) (vector-ref (entry! i) 2))
  (define (x-of i) (+ inset (* indent (source-row-depth (rows-ref rs i))) (if tree? (+ chevron gap) 0)))
  (define (width-of i) (max 0 (- w (x-of i) inset)))
  ;; what a row's element comes to at its row's width, in whole pixels, as rows are placed. It has its look
  ;; from the list, so it is a child first.
  (define (content-height i)
    (define view (view-of i))
    (unless (eq? (element-parent view) el)
      (replace-children! el (append (element-children el) (list view))))
    (define width (width-of i))
    (max 1 (exact-ceiling (size-h (layout-child! view (constraints width width 0 +inf.0))))))
  (define placed (if (content-height? el) (settle-content! el h content-height) (rows-shown el h)))
  (define shown (filter-not (lambda (p) (sep? el (placed-row-index p))) placed))
  ;; the focus in a row that leaves the view, or whose new element has nothing in its place, comes to the list
  (define held? (and focused (not (eq? focused el)) (memq el (element-ancestors focused))))
  (set-children! el (for/list ([p (in-list shown)]) (view-of (placed-row-index p))))
  (hash-set! (element-data el) 'row-views
             (for/hash ([p (in-list shown)])
               (define i (placed-row-index p))
               (values (source-row-key (rows-ref rs i)) (entry! i))))
  (when (and held? (not (memq el (element-ancestors focused))))
    (root-focus! r (if (and heir (memq el (element-ancestors heir))) heir el)))
  (for ([p (in-list shown)])
    (define i (placed-row-index p)) (define width (width-of i)) (define x (x-of i))
    (unless (content-height? el) (layout-child! (view-of i) (tight width (placed-row-height p))))
    (place-child! (view-of i) (if rtl? (- w x width) x) (+ (header-h el) (placed-row-y p)))))

;; Carries out what moves the list waited for (move!), with rows as high as measure says, and keeps where that leads and
;; the rows in view there. -> those rows
(define (settle-content! el h measure)
  (define data (element-data el))
  (define n (n-rows el))
  (define seps? (source-has-separators? (src el)))
  (define (height i) (if (and seps? (sep? el i)) sep-h (measure i)))
  (define room (rows-room el h))
  (define-values (top0 shift0) (kept-place el))
  (define-values (top1 shift1)
    (for/fold ([t top0] [s shift0]) ([m (in-list (hash-ref data 'moves '()))]) (moved el m t s height room)))
  (define-values (top shift) (settle top1 shift1 n height room))
  (keep-place! el top shift)
  (hash-remove! data 'moves)
  (define placed (rows-from top (exact-round shift) n height (max 0 (- h (header-h el)))))
  (hash-set! data 'placed placed)
  (when (hash-ref data 'hover #f)
    (define at (hash-ref data 'pointer))
    (hash-set! data 'hover (row-under el (car at) (cdr at))))
  placed)

;; ---- size ---------------------------------------------------------------------------------------

(define (intrinsic el)
  (define ex (extents el))
  (cond
    [(horizontal? el)
     (size (+ 8 (if (zero? (vector-length ex)) 0 (let ([e (vector-ref ex (sub1 (vector-length ex)))]) (+ (car e) (cdr e)))))
           (+ (row-h el) 8))]
    [ex
     (define font (look-ref (element-look el) 'font))
     (define s (src el)) (define rs (list-view-rows el))
     (define widest
       (for/fold ([m 0]) ([i (in-range (rows-count rs))])
         (define it (source-row-item (rows-ref rs i)))
         (define-values (lw lh) (text-size (source-label s it) font))
         (define d (source-detail s it))
         (max m (+ lw (if d (let-values ([(dw dh) (text-size d font)]) (+ dw 24)) 0)))))
     (define icons (if (icon-column? el 0 (rows-count rs)) (+ icon-size gap) 0))
     (size (max 120 (exact-ceiling (+ widest icons (* 2 (inset-of el)))))
           (+ (if (menu? el) menu-pad 0)
              (if (zero? (vector-length ex)) 0 (let ([e (vector-ref ex (sub1 (vector-length ex)))]) (+ (car e) (cdr e))))))]
    [else (size 200 (* 8 (row-h el)))]))

;; ---- accessibility ------------------------------------------------------------------------------

(define child-role (hasheq 'list 'list-item 'tree 'tree-item 'menu 'menu-item 'tab-list 'tab
                           'list-box 'list-box-option))

;; i -> how many of the rows up to it are no separators; at the number of rows, how many are not in all. Read once.
(define (ordinals el)
  (define v
    (hash-ref! (element-data el) 'ordinals
               (lambda ()
                 (for/fold ([acc '()] [n 0] #:result (list->vector (reverse (cons n acc)))) ([i (in-range (n-rows el))])
                   (define next (if (sep? el i) n (add1 n)))
                   (values (cons next acc) next)))))
  (lambda (i) (vector-ref v i)))

(define (a11y-rows el)
  (define rs (list-view-rows el)) (define s (src el)) (define role (list-view-role el))
  (define tree? (eq? role 'tree))
  (define sel (selected-index el))
  (define w (rect-w (element-bounds el)))
  (define shown (filter-not (lambda (s) (sep? el (car s))) (shown-rects el)))
  ;; which one of the rows that are no separators each is, and how many those are
  (define ordinal (if (and (source-has-separators? s) (not tree?)) (ordinals el) add1))
  (define count (cond [tree? #f] [(source-has-separators? s) (ordinal (rows-count rs))] [else (rows-count rs)]))
  (append
   (heading-nodes el)
   (for/list ([p (in-list shown)])
    (define i (car p)) (define rr (cdr p))
    (define r (rows-ref rs i)) (define it (source-row-item r))
    (define on? (source-enabled? s it))
    (define-values (pos size)
      (cond
        [tree?
         (define p (rows-parent-index rs i))
         (define sibs (if p (source-children s (source-row-item (rows-ref rs p))) (source-roots s)))
         (values (add1 (or (for/first ([x (in-list sibs)] [j (in-naturals)] #:when (equal? (source-key s x) (source-row-key r))) j) 0))
                 (length sibs))]
        [else (values (ordinal i) count)]))
    (define check (source-checked s it))
    (define popup (source-popup s it))   ; a menu's row that opens a submenu
    (vnode (source-row-key r)
           (if (and check (eq? role 'menu)) 'menu-item-checkbox (hash-ref child-role role 'list-item))
           (source-label s it)
           #:bounds (if (and (horizontal? el) (eq? (property el 'direction) 'rtl))
                        (rect (- w (rect-x rr) (rect-w rr)) (rect-y rr) (rect-w rr) (rect-h rr))
                        rr)
           #:states (append (if (selected-row? el i (source-row-key r) sel) '(selected) '()) (if on? '() '(disabled))
                            (case check [(on) '(checked)] [(off) '(checkbox-role)] [else '()])
                            (case (source-row-kind r) [(expanded) '(expanded)] [(collapsed) '(collapsed)] [else '()])
                            (case popup [(open) '(has-popup expanded)] [(closed) '(has-popup collapsed)] [else '()]))
           #:actions (cond
                       [(not on?) (hasheq)]
                       [else
                        (define key (source-row-key r))
                        (define (idx) (rows-index (list-view-rows el) key))
                        (define a (hasheq 'select (lambda (arg) (let ([j (idx)]) (when j (select-index! el j))))
                                          'press (lambda (arg) (activate! el (idx)))))
                        (case (source-row-kind r)
                          [(collapsed) (hash-set a 'expand (lambda (arg) (list-view-expand! el key #t)))]
                          [(expanded) (hash-set a 'collapse (lambda (arg) (list-view-expand! el key #f)))]
                          ;; to open its menu is to activate it
                          [else (if (eq? popup 'closed) (hash-set a 'expand (hash-ref a 'press)) a)])])
           #:element (row-view-of el (source-row-key r))
           #:presents (source-presents s it) #:text (lambda () (source-text s it))
           #:shortcut (source-detail s it)
           #:level (and tree? (add1 (source-row-depth r))) #:position pos #:set-size size))))

(define-element list-view
  #:style-names (#:parts (hover selected selected-hover selected-view indicator scroll-bar expander detail disabled))
  #:keeps '(top shift anchor)
  #:properties (append look-properties
                  (properties [source (list-source '()) measure paint accessibility #:contract item-source?]
                         [expanded (hash) measure paint accessibility #:contract (and/c hash? immutable?)]
                         [selected #f paint accessibility]
                         [row #f measure paint accessibility #:contract (or/c #f (procedure-arity-includes/c 2))]
                         [drag-row #f #:contract (or/c #f (procedure-arity-includes/c 1))]
                         [drop-row #f #:contract (or/c #f row-drop?)]
                         [show-mnemonics #f paint #:contract boolean?]
                         [row-height #f measure paint #:contract (or/c #f (>/c 0) 'content (procedure-arity-includes/c 1))]
                         [columns #f measure paint #:contract (or/c #f (listof column/c))]
                         [empty #f paint #:contract (or/c #f string?)]
                         [empty-while-arriving #f paint #:contract (or/c #f string?)]
                         [on-select #f #:contract (or/c #f (takes/c (-> any/c any)))]
                         [on-activate #f #:contract (or/c #f (takes/c (-> any/c any)))]
                         [on-expand #f #:contract (or/c #f (takes/c (-> any/c boolean? any)))]
                         [activate-on 'double #:contract (or/c 'double 'click)]
                         [selection 'one paint accessibility #:contract (or/c 'one 'many)]
                         [selected-keys (set) paint accessibility #:contract keys/c]
                         [on-select-keys #f #:contract (or/c #f (takes/c (-> any/c any)))]
                         [sorted #f paint accessibility
                                 #:contract (or/c #f (cons/c exact-nonnegative-integer? (or/c 'ascending 'descending)))]
                         [on-sort #f accessibility
                                  #:contract (or/c #f (takes/c (-> exact-nonnegative-integer? (or/c 'ascending 'descending) any)))]))
  #:content 'source
  #:intrinsic intrinsic
  #:layout layout
  #:paint paint
  #:paint-over paint-drop-mark
  #:drag drag-at
  #:drop drop-of
  #:on-event on-event
  #:pans (lambda (el) (if (and (not (measured? el)) (seen el)) '(y) '()))
  #:focusable? #t
  #:repaint-boundary? #t   ; the first and the last row may show in part
  #:role 'list
  ;; 'select takes a row's key, so a row that is not in view can be chosen and shown
  #:semantics (lambda (el)
                (semantics #:role (list-view-role el)
                           #:states (append (if (many? el) '(multiselectable) '())
                                            (if (rows-arriving? (list-view-rows el)) '(busy) '()))
                           #:actions (hasheq 'select (lambda (key) (list-view-select! el key)))))
  ;; a list of several takes Select All from a menu, as it takes the shortcut
  #:edits (lambda (el) (if (and (many? el) (element-enabled? el)) (hasheq 'select-all (positive? (n-rows el))) (hasheq)))
  #:rows a11y-rows
  #:active-row (lambda (el)
                 (define on (heading-on el))
                 (if on (heading-key on) (property el 'selected))))
;; The element styles of a list in a popup and of a strip of tabs name the same parts.
(define-style-names popup-list #:from list-view)
(define-style-names tab-list #:from list-view)
