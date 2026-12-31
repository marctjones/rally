#lang racket/base
;; Where the rows are in the list, and which one is at a place.
(require racket/list racket/math "../../base/geom.rkt" "../../tree/element.rkt" "../../base/row-scroll.rkt" "../row-viewport.rkt" "state.rkt" "kind.rkt" "rows.rkt" "measured.rkt")
(provide rows-shown list-view-top rows-in-view list-view-visible-rows row-rect shown-rects beside-rects list-view-row-rect row-at list-view-row-at)

;; The rows that show, in part or whole, y from where the rows start; of tiles, the lines.
(define (rows-shown el [h (rect-h (element-bounds el))])
  (cond
    [(content-height? el)
     (define n (n-rows el))      ; rows that went since they were placed: the next layout places what there is
     (filter (lambda (p) (< (placed-row-index p) n)) (list-state-placed (state el)))]
    [else (viewport-rows (viewport-of el h))]))
(define (list-view-top el)
  (cond
    [(measured? el) 0]
    [else
     (define shown (rows-shown el))
     (define-values (top _shift) (place el))
     (* (across el) (if (pair? shown) (placed-row-index (car shown)) top))]))
;; How many rows fit whole from the first in view on: a page.
(define (rows-in-view el)
  (cond
    [(measured? el) (n-rows el)]
    [else
     (define-values (top _shift) (place el))
     (define usual (line-h el))
     (* (across el) (whole-rows top (lines-of el (n-rows el)) (if (tiled? el) (lambda (line) usual) (height-of el)) (max 0 (- (rect-h (element-bounds el)) (rows-top el) (list-pad-of el)))))]))
(define (list-view-visible-rows el) (rows-in-view el))

;; Row i's rectangle in the element's coordinates (start-relative along a horizontal strip).
(define (row-rect el i)
  (define b (element-bounds el))
  (define ex (extents el))
  (cond
    [(tiled? el)
     (define-values (top shift) (place el))
     (tile-rect el i (+ (rows-top el) (- (* (line-h el) (- (quotient i (across el)) top)) (exact-round shift))) (rect-w b))]
    [(horizontal? el) (let ([e (vector-ref ex i)]) (rect (car e) 0 (cdr e) (rect-h b)))]
    [ex (let ([e (vector-ref ex i)]) (rect 0 (car e) (rect-w b) (cdr e)))]
    ;; a row that a layout placed is where it was placed: the heights of others are a guess
    [(and (content-height? el) (findf (lambda (p) (= (placed-row-index p) i)) (rows-shown el)))
     => (lambda (p) (rect 0 (+ (rows-top el) (placed-row-y p)) (rect-w b) (placed-row-height p)))]
    [else
     (define-values (top shift) (place el))
     (define height (height-of el))
     (define from-top                     ; the heights between, for a row that may be out of view
       (if (< i top)
           (- (for/sum ([j (in-range i top)]) (height j)))
           (for/sum ([j (in-range top i)]) (height j))))
     (rect 0 (+ (rows-top el) (- from-top (exact-round shift))) (rect-w b) (height i))]))
;; Item i's tile in a line at y of a list w wide; its sides are at whole pixels.
(define (tile-rect el i y w)
  (define n (across el))
  (define inset (inset-of el))
  (define column (remainder i n))
  (define (side c) (+ inset (exact-round (* c (/ (max 0 (- w (* 2 inset))) n)))))
  (define-values (start end) (values (side column) (side (add1 column))))
  (rect (if (eq? (property el 'direction) 'rtl) (- w end) start) y (- end start) (line-h el)))
;; The rows that show, each (cons index rectangle); w and h: the list's size, for a layout that is about to give it another.
(define (shown-rects el [w (rect-w (element-bounds el))] [h (rect-h (element-bounds el))])
  (cond
    [(tiled? el)
     (define-values (n beside y0) (values (n-rows el) (across el) (rows-top el)))
     (for*/list ([p (in-list (rows-shown el h))]
                 [i (in-range (* beside (placed-row-index p)) (min n (* beside (add1 (placed-row-index p)))))])
       (cons i (tile-rect el i (+ y0 (placed-row-y p)) w)))]
    [(measured? el) (for/list ([i (in-range (n-rows el))]) (cons i (row-rect el i)))]
    [else
     (define y0 (rows-top el))
     (for/list ([p (in-list (rows-shown el h))])
       (cons (placed-row-index p) (rect 0 (+ y0 (placed-row-y p)) w (placed-row-height p))))]))

;; The rows that a page back and a page on would show, as shown-rects has those that show, which are given: -> those before and those after.
(define (beside-rects el shown)
  (cond
    [(or (null? shown) (measured? el)) (values '() '())]
    [else
     (define-values (first-shown last-shown) (values (car shown) (last shown)))
     (define page (length shown))
     (define before (range (max 0 (- (car first-shown) page)) (car first-shown)))
     (define after (range (add1 (car last-shown)) (min (n-rows el) (+ (car last-shown) 1 page))))
     (define (tile i) (cons i (row-rect el i)))
     (cond
       [(tiled? el) (values (map tile before) (map tile after))]
       [else
        (define height (height-of el))
        (define w (rect-w (cdr first-shown)))
        (values
         (for/fold ([placed '()] [y (rect-y (cdr first-shown))] #:result placed) ([i (in-list (reverse before))])
           (define h (height i))
           (values (cons (cons i (rect 0 (- y h) w h)) placed) (- y h)))
         (for/fold ([placed '()] [y (rect-bottom (cdr last-shown))] #:result (reverse placed)) ([i (in-list after)])
           (define h (height i))
           (values (cons (cons i (rect 0 y w h)) placed) (+ y h))))])]))

(define (list-view-row-rect el i) (row-rect el i))

(define (row-at el x y)
  (define ex (extents el))
  (define w (rect-w (element-bounds el)))
  (cond
    [(horizontal? el)
     (define x* (if (eq? (property el 'direction) 'rtl) (- w x) x))
     (for/first ([e (in-vector ex)] [i (in-naturals)] #:when (<= (car e) x* (+ (car e) (cdr e)))) i)]
    [ex (for/first ([e (in-vector ex)] [i (in-naturals)] #:when (and (<= (car e) y) (< y (+ (car e) (cdr e))))) i)]
    [(< y (rows-top el)) #f]
    [else (for/first ([s (in-list (shown-rects el))] #:when (and (< -1 (- y (rect-y (cdr s))) (rect-h (cdr s)))
                                                                  (or (not (tiled? el)) (< -1 (- x (rect-x (cdr s))) (rect-w (cdr s))))))
            (car s))]))

(define (list-view-row-at el x y) (row-at el x y))
