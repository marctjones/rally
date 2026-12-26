#lang racket/base
;; A cell's own borders (rally #484). A style's #:border names a line for each edge. Width #f is the theme's
;; border-width; colour #f is the theme's stroke. Two neighbours that name their shared edge: the wider line, and if
;; they are as wide the one above or to the left. A merged cell takes the border of its range, from the style of its
;; first cell, on the range's outer edges. Frozen rows and columns clip a border as they clip the cell.
(require "../../drawing/gfx.rkt" "../../drawing/theme.rkt" "../../mechanisms/grid-source.rkt"
         "../../runtime/element-services.rkt" "../../paint-kit/base.rkt" "table.rkt" "merges.rkt" "styled.rkt")
(provide paint-cell-border!)

(define (theme-width el)
  (hash-ref (theme-metrics (element-theme el)) 'border-width
            (lambda () (look-ref (element-look el) 'border-width 1))))
(define (line-width el ln) (or (cell-line-width ln) (theme-width el)))
(define (line-color el ln) (cell-color el (or (cell-line-color ln) 'stroke)))

;; The wider line; when they are as wide, `keep` is the one above or to the left.
(define (choice el a b keep)
  (cond [(not a) b] [(not b) a]
        [(> (line-width el a) (line-width el b)) a]
        [(< (line-width el a) (line-width el b)) b]
        [else keep]))

(define (origin el r c)
  (define m (merged el r c))
  (if m (values (grid-range-top m) (grid-range-left m) m) (values r c #f)))

(define (border-at el r c)
  (define-values (r0 c0 _) (origin el r c))
  (define st (style-at el r0 c0))
  (and st (cell-style-border st)))
(define (edge-at el r c which)
  (define b (border-at el r c))
  (and b (case which
           [(top) (cell-border-top b)] [(right) (cell-border-right b)]
           [(bottom) (cell-border-bottom b)] [(left) (cell-border-left b)])))

;; The line this cell draws on an edge: its own, or the neighbour's facing it, whichever is wider. When they are as
;; wide, the line of the cell above or to the left is kept. A merged range is one cell, so its neighbours are those
;; past the range's outer edges.
(define (shown-edge el r c which)
  (define-values (r0 c0 m) (origin el r c))
  (define r1 (if m (grid-range-bottom m) r0))
  (define c1 (if m (grid-range-right m) c0))
  (define own (edge-at el r0 c0 which))
  (define other
    (case which
      [(top) (and (positive? r0) (edge-at el (sub1 r0) c0 'bottom))]
      [(bottom) (and (< r1 (sub1 (nrows el))) (edge-at el (add1 r1) c0 'top))]
      [(left) (and (positive? c0) (edge-at el r0 (sub1 c0) 'right))]
      [(right) (and (< c1 (sub1 (ncols el))) (edge-at el r0 (add1 c1) 'left))]))
  (choice el own other (case which [(top left) other] [else own])))

(define (draw-line! g color width kind x0 y0 x1 y1)
  (case kind
    [(dashed dotted)
     (define dx (- x1 x0)) (define dy (- y1 y0))
     (define len (sqrt (+ (* dx dx) (* dy dy))))
     (when (positive? len)
       (define on (if (eq? kind 'dotted) width (max 3 (* 3 width))))
       (define off (if (eq? kind 'dotted) (max 2 (* 2 width)) on))
       (let loop ([t 0])
         (when (< t len)
           (define t1 (min len (+ t on)))
           (define (at u) (values (+ x0 (* dx (/ u len))) (+ y0 (* dy (/ u len)))))
           (define-values (xa ya) (at t))
           (define-values (xb yb) (at t1))
           (stroke-line! g color width xa ya xb yb)
           (loop (+ t1 off)))))]
    [else
     (cond
       [(= y0 y1) (fill-rect! g color (min x0 x1) (- y0 (/ width 2)) (abs (- x1 x0)) width)]
       [(= x0 x1) (fill-rect! g color (- x0 (/ width 2)) (min y0 y1) width (abs (- y1 y0)))]
       [else (stroke-line! g color width x0 y0 x1 y1)])]))

(define (paint-cell-border! el g r c x y cw rh)
  (unless (or (covered? el r c) (new-row? el r))
    (define m (merged el r c))
    (define r0 (if m (grid-range-top m) r))
    (define c0 (if m (grid-range-left m) c))
    (define (edge! which)
      (define ln (shown-edge el r0 c0 which))
      (when ln
        (define w (line-width el ln))
        (define color (line-color el ln))
        (define kind (cell-line-kind ln))
        (case which
          [(top) (draw-line! g color w kind x y (+ x cw) y)]
          [(bottom) (draw-line! g color w kind x (+ y rh) (+ x cw) (+ y rh))]
          [(left) (draw-line! g color w kind x y x (+ y rh))]
          [(right) (draw-line! g color w kind (+ x cw) y (+ x cw) (+ y rh))])))
    (edge! 'top) (edge! 'right) (edge! 'bottom) (edge! 'left)))
