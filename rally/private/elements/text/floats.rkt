#lang racket/base
;; What stands beside, over or under a text view's text in view (rally #537; docs/DESIGN.md section 11, C2b), and where: as it is drawn, pressed on, laid out and told of. What each takes
;; of the rows is the flow's (text-flow/beside.rkt).
;;
;;   (floats-shown el)        those of the text, as (listof shown-float), in its order
;;   (edge-floats-shown el)   those of the headers, the footers and the texts at the pages' feet, pictures alone: no element shows there
;;   (float-spot s)           one as what a line shows (flow-shown), with its bounds in the view
;;   (picture-at el x y)      where in the text the character is that has the picture at a point, or #f
(require racket/list "../../base/geom.rkt" "../../tree/element.rkt" "../../tree/floating.rkt" "../../tree/text-decoration.rkt" "../../mechanisms/text-flow.rkt" "../../mechanisms/placed-text.rkt" "../../mechanisms/text-floats.rkt"
         "../../mechanisms/page-layout.rkt" "state.rkt" "column.rkt" "sheets.rkt" "geometry.rkt" "edges.rkt")
(provide floats-shown edge-floats-shown (struct-out shown-float) float-spot float-under? picture-at)

;; sheet: the paper that a picture is cut at, or #f
(struct shown-float (float bounds sheet))
(define (float-content s) (floating-content (float-what (shown-float-float s))))
(define (float-under? s) (eq? 'under (floating-stands (float-what (shown-float-float s)))))
(define (float-spot s) (define at (float-at (shown-float-float s))) (flow-shown (float-content s) at (add1 at) (shown-float-bounds s)))

;; The view of a text in a margin has none: the view that it is in draws them, at their places on the paper.
(define (floats-shown el)
  (define f (and (property el 'floating) (not (margin-view? el)) (flow-of el)))
  (cond
    [(not (and f (text-flow-floats f))) '()]
    [(paper el)
     (define p (pages-of el f))
     (append*
      (for/list ([sheet (in-list (sheets-in-view el))])
        (define-values (n y) (values (car sheet) (cdr sheet)))
        (define on (paged-page-setup p n))
        (define-values (tx _w) (sheet-column el n))
        (standing-on el n on y (+ y (paged-top p n)) (paged-room p n) tx (placement f (filter (lambda (r) (not (repeated-row? r))) (rows-of-sheet el n y))))))]
    [else
     (define-values (from to) (band el))
     ;; one is in view while the row that it goes by is not
     (define-values (up down) (floats-far f))
     (for*/list ([s (in-list (floats-standing (placed-between el (- from down) (+ to up)) (text-left el)))] [b (in-value (standing-bounds s))] #:when (and (< (rect-y b) to) (> (rect-bottom b) from)))
       (shown-float (standing-float s) b #f))]))
(define (standing-on el n on y text-y text-high left p)
  (define paper (rect (sheet-left el n) y (sheet-width on) (sheet-height on)))
  (for/list ([s (in-list (floats-standing p left (sheet-place y (sheet-height on) text-y text-high)))]) (shown-float (standing-float s) (standing-bounds s) paper)))

(define (edge-floats-shown el)
  (cond
    [(not (and (paper el) (property el 'floating))) '()]
    [else
     (define p (pages-of el (flow-of el)))
     (append*
      (for*/list ([sheet (in-list (sheets-in-view el))] [e (in-list (edges-of-sheet el (car sheet) (cdr sheet)))] #:when (text-flow-floats (placement-flow (edge-placement e))))
        (define-values (n y) (values (car sheet) (cdr sheet)))
        (define on (paged-page-setup p n))
        (define-values (tx _w) (sheet-column el n))
        (filter (lambda (s) (inline-image? (float-content s))) (standing-on el n on y (+ y (paged-top p n)) (paged-room p n) tx (edge-placement e)))))]))

(define (picture-at el x y)
  (for/last ([s (in-list (floats-shown el))]
             #:when (and (inline-image? (float-content s)) (not (float-under? s)) (inside? (shown-float-bounds s) x y) (or (not (shown-float-sheet s)) (inside? (shown-float-sheet s) x y))))
    (float-at (shown-float-float s))))
(define (inside? r x y) (and (<= (rect-x r) x) (< x (rect-right r)) (<= (rect-y r) y) (< y (rect-bottom r))))
