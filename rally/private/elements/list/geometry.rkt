#lang racket/base
;; Where the rows are in the list, and which one is at a place.
(require racket/list racket/math "../../base/geom.rkt" "../../tree/element.rkt" "../../base/row-scroll.rkt" "../row-viewport.rkt" "state.rkt" "kind.rkt" "rows.rkt" "measured.rkt")
(provide rows-shown list-view-top rows-in-view list-view-visible-rows row-rect shown-rects list-view-row-rect row-at list-view-row-at)

;; The rows that show, in part or whole, y from where the rows start.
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
     (if (pair? shown) (placed-row-index (car shown)) top)]))
;; How many rows fit whole from the first in view on: a page.
(define (rows-in-view el)
  (cond
    [(measured? el) (n-rows el)]
    [else
     (define-values (top _shift) (place el))
     (whole-rows top (n-rows el) (height-of el) (max 0 (- (rect-h (element-bounds el)) (rows-top el) (list-pad-of el))))]))
(define (list-view-visible-rows el) (rows-in-view el))

;; Row i's rectangle in the element's coordinates (start-relative along a horizontal strip).
(define (row-rect el i)
  (define b (element-bounds el))
  (define ex (extents el))
  (cond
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
;; The rows that show, each (cons index rectangle).
(define (shown-rects el)
  (cond
    [(measured? el) (for/list ([i (in-range (n-rows el))]) (cons i (row-rect el i)))]
    [else
     (define w (rect-w (element-bounds el))) (define y0 (rows-top el))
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
    [(< y (rows-top el)) #f]
    [else (for/first ([s (in-list (shown-rects el))] #:when (< -1 (- y (rect-y (cdr s))) (rect-h (cdr s)))) (car s))]))

(define (list-view-row-at el x y) (row-at el x y))
