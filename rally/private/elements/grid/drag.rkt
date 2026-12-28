#lang racket/base
;; Dragging cells, and dropping among them (rally #278).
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
(require racket/contract/base racket/match "../../base/geom.rkt" "../../drawing/gfx.rkt" "../../tree/element.rkt" "../../tree/action.rkt"
         "../text-drag.rkt" "../../tree/drag.rkt" "../../mechanisms/grid-source.rkt" "../../paint-kit/base.rkt" "state.rkt" "table.rkt" "merges.rkt"
         "heights.rkt" "geometry.rkt" "selection.rkt" "editing.rkt" "editor.rkt")
(provide grid-place/c (struct-out grid-drop) make-grid-drop held-at hold-cells! let-cells-go! drag-cells paint-cells-drop drop-of)

;; Where a drop goes: a cell, or before a row or a column, which may be one past the last.
(define grid-place/c
  (or/c (list/c 'cell index/c index/c) (list/c 'before-row index/c) (list/c 'before-column index/c)))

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
  (when (perform #:default #f #:element el #:name 'on-column-move (property el 'on-column-move) from to before)
    (set-uncontrolled! el 'column-widths (for/hash ([(c w) (in-hash (property el 'column-widths))]) (values (goes-to c) w)))
    (select! el (grid-selection 0 at (last-row el) (+ at n -1)) #:scroll-to 'active)
    (invalidate! el '(measure paint accessibility))))

(define (hold-cells! el e x y)
  (set-grid-state-cells-held! (state el) #f)
  (define what (held-at el x y))
  (define range (and what (grid-view-selected-range el)))
  (define f (property el 'drag-cells))
  (define d (and what (or (and f (perform #:default #f #:element el #:name 'drag f what range))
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

;; Where a drop at e would go and how: (values place action), both #f when it is not taken.
(define (cells-drop-at el e)
  (define over (grid-drop-over (property el 'drop-cells)))
  (define taken
    (for/or ([place (in-list (drop-places el e (- (drop-event-x e) (view-x el)) (drop-event-y e)))])
      (define action (perform #:default #f #:element el #:name 'drop over e place))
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
                                         (when place (perform #:element el #:name 'drop (grid-drop-on-drop d) e action place))])))))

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
       (define left (if (< c (frozen-columns el)) gw (body-left el)))
       (call-with-clip g left top (max 0 (- w left)) (max 0 (- h top))
         (lambda ()
           (stroke-rect! g color 2 (+ x 1) (+ y 1) (- (+ (column-left el (+ c columns -1)) (col-w el (+ c columns -1))) x 2)
                         (let ([end (min (nrows el) (+ r rows))])
                           (- (if (<= end (frozen el)) (heights el r end) (- (row-line el end) y)) 2)))))]
      [(list 'before-row r)
       (define y (- (if (zero? r) hh (+ (row-top el (sub1 r)) ((height-of el) (sub1 r)))) 1))
       (when (>= y (sub1 hh)) (fill-rect! g color 0 y w 2))]
      [(list 'before-column c)
       (define x (- (if (zero? c) gw (+ (column-left el (sub1 c)) (col-w el (sub1 c)))) 1))
       (when (>= x (sub1 (if (<= c (frozen-columns el)) gw (body-left el)))) (fill-rect! g color x 0 2 h))])))
(define (drop-of el)
  (if (grid-view-editing? el)
      (text-line-drop el (line-of el) #:area (lambda (x y) (let ([b (editor-area el (- x (view-x el)) y)]) (and b (rect-translate b (view-x el) 0))))
                      #:at? (lambda (x y) (let ([x (- x (view-x el))]) (and (not (on-bar? el x y)) (on-editor? el x y)))))
      (cells-drop-of el)))
