#lang racket/base
;; The borders of cells (rally #484): the lines that a cell-style asks for along a cell's edges, over the grid's own. Loaded for the first cell that has one.
;;
;; A grid line is the last pixel of the cell before it, and a border of one pixel is in its place; a wider one goes over the edge to both sides.
;; At the table's own left and top edge there is no cell before, and a border is inside.
;; Two neighbours may each ask for a line at the edge between them. The wider one shows, and of two as wide that of the cell on the left or
;; above; it is drawn once. They are found by where they are drawn, so this is so as well where a frozen row or column meets one that scrolls,
;; and not when what met there has scrolled away.
(require racket/list "../../drawing/gfx.rkt" "../../drawing/path.rkt" "../../mechanisms/grid-source.rkt"
         (only-in "styled.rkt" bordered-border bordered-part bordered-x bordered-y bordered-w bordered-h bordered-xs bordered-ys bordered-first-row?
                  bordered-first-column?))
(provide paint-borders!)

;; One line to draw, `wide` across: from `from` on, `long`, along the edge at `at`.
(struct edge (line wide part down? at from long inside?) #:authentic)

;; draw-in: (draw-in part draw) draws in a part's clip. width-of and color-of: a line's, the theme's where it names none.
(define (paint-borders! g cells draw-in width-of color-of)
  (define found (make-hash))
  ;; `first?`: asked for by the cell to the left or above
  (define (ask! line part down? at from long inside? first?)
    (when line
      (define wide (width-of line))
      (define key (list down? (exact->inexact at) (exact->inexact from)))
      (define other (hash-ref found key #f))
      (when (or (not other) (> wide (edge-wide other)) (and (= wide (edge-wide other)) first?))
        (hash-set! found key (edge line wide part down? at from long inside?)))))
  (for ([b (in-list cells)])
    (define-values (border part) (values (bordered-border b) (bordered-part b)))
    (define-values (x y) (values (bordered-x b) (bordered-y b)))
    (for ([s (in-list (bordered-xs b))])
      (ask! (cell-border-top border) part #f y (car s) (cdr s) (bordered-first-row? b) #f)
      (ask! (cell-border-bottom border) part #f (+ y (bordered-h b)) (car s) (cdr s) #f #t))
    (for ([s (in-list (bordered-ys b))])
      (ask! (cell-border-left border) part #t x (car s) (cdr s) (bordered-first-column? b) #f)
      (ask! (cell-border-right border) part #t (+ x (bordered-w b)) (car s) (cdr s) #f #t)))
  ;; the wider ones last, over the others where they meet; and in one order, whatever the hash's is
  (define edges (sort (hash-values found) edge<?))
  (for ([group (in-list (group-by edge-part edges))])
    (draw-in (edge-part (car group)) (lambda () (for ([e (in-list group)]) (draw-edge! g e (color-of (edge-line e))))))))

(define (edge<? a b)
  (define (order e) (list (edge-wide e) (if (edge-down? e) 1 0) (edge-at e) (edge-from e)))
  (let loop ([a (order a)] [b (order b)])
    (and (pair? a) (or (< (car a) (car b)) (and (= (car a) (car b)) (loop (cdr a) (cdr b)))))))

(define (box x y w h) `((move ,x ,y) (line ,(+ x w) ,y) (line ,(+ x w) ,(+ y h)) (line ,x ,(+ y h)) (close)))
(define (draw-edge! g e color)
  (define w (edge-wide e))
  (define before (if (edge-inside? e) 0 (max 1 (floor (/ (+ w 1) 2)))))
  (define at (- (edge-at e) before))
  (define-values (from long) (values (edge-from e) (edge-long e)))
  (define (dashes! dash gap)
    (define n (max 1 (round (/ long (+ dash gap)))))      ; whole ones for each cell, so that they stay in place as the grid scrolls
    (define step (/ long n))
    (fill-path! g color
                (path (append* (for/list ([i (in-range n)])
                                 (define a (+ from -1 (round (* i step))))
                                 (if (edge-down? e) (box at a w dash) (box a at dash w)))))
                0 0))
  (case (cell-line-kind (edge-line e))
    ;; from the corner's grid line to the next one's
    [(solid) (define-values (start whole) (values (- from (max 1 before)) (+ long (max w 1))))
             (if (edge-down? e) (fill-rect! g color at start w whole) (fill-rect! g color start at whole w))]
    [(dashed) (dashes! (* 3 (max 1 w)) (* 2 (max 1 w)))]
    [(dotted) (dashes! w (max 2 w))]))
