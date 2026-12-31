#lang racket/base
;; Where the cells are in the view, and what is at a place in it. Everything here is reckoned from what the grid keeps of its place
;; (state.rkt) and from the table as it is now.
(require racket/match racket/math racket/list "../../base/geom.rkt" "../../tree/element.rkt" "../../mechanisms/input.rkt"
         "../../mechanisms/grid-source.rkt" "../../base/row-scroll.rkt" "../row-viewport.rkt" "state.rkt" "table.rkt" "merges.rkt" "heights.rkt")
(provide edge-grab full-h settled-merges merges-shown merge-shown-at merge-rect bar-size body-n body-height bars settled-bars settled-rows bar-down?
  bar-across? view-w view-h view-x view-x-of body-left columns-room most-x place page-rows viewport-of report-scroll! grid-view-visible-rows scroll-x first-column grid-view-top
  grid-view-left rows-shown shown-rows rows-beside shown-columns grid-view-cell-rect cell-rect hit row-edge-at edge-at beside-view? on-bar? row-top far row-line
  column-left intrinsic)

(define edge-grab 4)    ; how near a heading's right edge the pointer resizes the column
(define (full-w el) (rect-w (element-bounds el)))
(define (full-h el) (rect-h (element-bounds el)))
;; Those in view, or of other rows, given in order: a hash from each row to the ranges that it has a part of, empty when it has none.
(define (merges-shown el [these #f])
  (or (and (not these) (settled-merges))
      (let ([rows (if (merges? el) (or these (shown-rows el)) '())] [cols (if (merges? el) (shown-columns el) '())])
        (define-values (frozen-rows body-rows) (partition (lambda (r) (< r (frozen el))) rows))
        (define-values (frozen-cols body-cols) (partition (lambda (p) (< (car p) (frozen-columns el))) cols))
        (define found
          (append* (for*/list ([rs (in-list (list frozen-rows body-rows))] #:when (pair? rs) [cs (in-list (list frozen-cols body-cols))] #:when (pair? cs))
                     (merges-in el (car rs) (car (first cs)) (last rs) (car (last cs))))))
        (for*/fold ([h (for/hasheqv ([r (in-list rows)]) (values r '()))])
                   ([m (in-list (remove-duplicates found))] [r (in-list rows)]
                    #:when (<= (grid-range-top m) r (grid-range-bottom m)))
          (hash-update h r (lambda (ms) (cons m ms)) '())))))
(define (merge-shown-at el r c) (merge-of (hash-ref (merges-shown el) r '()) r c))
;; The whole of m in the view's coordinates. One that goes over the edge of the frozen rows or columns is drawn in parts, each cut at
;; that edge: where its frozen part is, and where the part that scrolls is. r and c: a cell of the part that is asked about.
(define (merge-rect el m r c)
  (match-define (grid-range top left bottom right) m)
  (define f (frozen el)) (define fc (frozen-columns el))
  (define end (add1 bottom))
  (define above (if (< top f) (heights el top (min f end)) 0))          ; how much of it the frozen rows are
  (define body-start (if (> end f) (row-line el (max f top)) 0))
  (define body (if (> end f) (- (row-line el end) body-start) 0))
  (rect (- (+ (gutter-w el) (columns-before el left)) (if (< c fc) 0 (exact-round (scroll-x el))))
        (if (< r f) (+ (heading-h el) (heights el 0 top)) (- body-start above))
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

;; Where the columns that scroll begin, how much room they have, and how far they scroll: scroll-x is 0 where the first of them stands there.
(define (body-left el) (+ (gutter-w el) (columns-before el (frozen-columns el))))
(define (columns-room el) (max 0 (- (view-w el) (body-left el))))
(define (most-x el) (max 0 (- (columns-before el (ncols el)) (columns-before el (frozen-columns el)) (columns-room el))))
;; Tells the application which cells are in view, when they are others than it was last told. Before the first layout there
;; are none to speak of.
(define (report-scroll! el)
  (when (and (property el 'on-scroll) (not (rect-empty? (element-bounds el))))
    (define rows (filter (lambda (r) (>= r (frozen el))) (shown-rows el)))
    (define columns (filter (lambda (c) (>= c (frozen-columns el))) (map car (shown-columns el))))
    (define range (and (pair? rows) (pair? columns) (grid-range (first rows) (first columns) (last rows) (last columns))))
    (unless (equal? range (grid-state-reported (state el)))
      (set-grid-state-reported! (state el) range)
      (run-callback! el 'on-scroll range))))
;; The view on the rows under the frozen ones, which it counts from.
(define (viewport-of el)
  (define f (frozen el)) (define k (kept-of el))
  (define view (- (view-h el) (body-top el)))
  (row-viewport el (body-n el) (body-height el) (max 0 view) (max (row-h el) view) (max 0 (- (kept-top k) f)) (kept-down k)
                (lambda (i shift) (keep-rows! el (+ f i) shift))
                (lambda () (invalidate! el '(paint accessibility)) (report-scroll! el))
                #f))
(define (place el) (viewport-place (viewport-of el)))
;; How many rows fit whole from row i down (way 1) or above it (-1), counted on past the table's end in usual rows: a page.
(define (page-rows el i way)
  (define n (body-n el)) (define height (body-height el))
  (let loop ([j (if (= way 1) i (sub1 i))] [left (max 0 (- (view-h el) (body-top el)))] [count 0])
    (cond [(< -1 j n) (define h (height j))
                      (if (<= h left) (loop (+ j way) (- left h) (add1 count)) (max 1 count))]
          [else (max 1 (+ count (exact-floor (/ left (row-h el)))))])))
(define (grid-view-visible-rows el) (let-values ([(i _shift) (place el)]) (page-rows el i 1)))   ; how many below the frozen ones fit whole
(define (kept-column el) (max (frozen-columns el) (min (kept-left (kept-of el)) (max 0 (sub1 (ncols el))))))
(define (scroll-x el)
  (define c (kept-column el))
  (max 0 (min (most-x el) (+ (- (columns-before el c) (columns-before el (frozen-columns el))) (min (col-w el c) (kept-across (kept-of el)))))))
;; What is drawn, and what the pointer is on, is at whole pixels: the first column there that is not frozen, with how much of it is out of
;; the view; and the rows, below.
(define (first-column el [x (exact-round (scroll-x el))])
  ;; from the column kept as the first, which is the one unless the view reached the end of the columns
  (define from (kept-column el)) (define fc (frozen-columns el))
  (let loop ([c from] [out (- (+ x (columns-before el fc)) (columns-before el from))])
    (cond [(and (< out 0) (> c fc)) (loop (sub1 c) (+ out (col-w el (sub1 c))))]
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
        (define-values (frozen-rows _y)
          (for/fold ([acc '()] [y (heading-h el)]) ([r (in-range f)])
            (define h (height r))
            (values (cons (placed-row r y h) acc) (+ y h))))
        (append (reverse frozen-rows)
                (for/list ([p (in-list (viewport-rows (viewport-of el)))])
                  (placed-row (+ f (placed-row-index p)) (+ top (placed-row-y p)) (placed-row-height p)))))))
;; The rows that a page back and a page on would show, placed as those that show: -> those before and those after. None is frozen.
(define (rows-beside el)
  (define height (height-of el)) (define f (frozen el))
  (define scrolling (filter (lambda (p) (>= (placed-row-index p) f)) (rows-shown el)))
  (cond
    [(null? scrolling) (values '() '())]
    [else
     (define page (length scrolling))
     (define-values (top bottom) (values (car scrolling) (last scrolling)))
     (values
      (for/fold ([acc '()] [y (placed-row-y top)] #:result acc)
                ([r (in-range (sub1 (placed-row-index top)) (sub1 (max f (- (placed-row-index top) page))) -1)])
        (define h (height r))
        (values (cons (placed-row r (- y h) h) acc) (- y h)))
      (for/fold ([acc '()] [y (row-bottom bottom)] #:result (reverse acc))
                ([r (in-range (add1 (placed-row-index bottom)) (min (nrows el) (+ (placed-row-index bottom) 1 page)))])
        (define h (height r))
        (values (cons (placed-row r y h) acc) (+ y h))))]))
(define (shown-rows el) (map placed-row-index (rows-shown el)))
(define (row-shown el r) (findf (lambda (p) (= (placed-row-index p) r)) (rows-shown el)))
(define (row-bottom p) (+ (placed-row-y p) (placed-row-height p)))
;; The columns drawn and their x: the frozen ones, then from left, each while they start inside the view.
(define (shown-columns el)
  (define w (view-w el)) (define fc (frozen-columns el)) (define gw (gutter-w el))
  (define-values (left out) (first-column el))
  (define (from c x end)
    (if (or (>= c end) (>= x w)) '() (cons (cons c x) (from (add1 c) (+ x (col-w el c)) end))))
  (append (from 0 gw fc) (from left (- (+ gw (columns-before el fc)) out) (ncols el))))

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
            (merge-rect el m r c))]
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
          [else (let loop ([c (if (< x (body-left el)) 0 left)] [at (if (< x (body-left el)) (gutter-w el) (- (body-left el) across))])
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
                       (and (> edge (if (< (car p) (frozen-columns el)) (gutter-w el) (body-left el))) (<= (abs (- x edge)) edge-grab))))
    (car p)))
(define (beside-view? el x) (or (< x 0) (>= x (view-w el))))
(define (on-bar? el x y)
  (or (and (bar-down? el) (beside-view? el x)) (and (bar-across? el) (>= y (view-h el)))))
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
(define (column-left el c) (- (+ (gutter-w el) (columns-before el c)) (if (< c (frozen-columns el)) 0 (scroll-x el))))

(define (intrinsic el)
  (follow! el)
  (define cols (min 5 (ncols el)))
  (size (+ (gutter-w el) (for/sum ([c (in-range cols)]) (col-w el c)) 1)
        (let ([n (min 10 (nrows el))]) (+ (heading-h el) (heights el 0 n) (* (row-h el) (max 0 (- 3 n))) 1))))
