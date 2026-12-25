#lang racket/base
;; The borders of cells (rally #484): the lines that a cell-style asks for along a cell's edges, over the grid's own.
;;
;; A grid line is the last pixel of the cell before it, and a border of one pixel is in its place; a wider one goes over the edge to both sides.
;; At the table's own left and top edge there is no cell before, and a border is inside.
;; Two neighbours may each ask for a line at the edge between them. The wider one shows; of the same width a double one before a solid
;; one, a dashed one and a dotted one; and of the same kind that of the cell on the left or above. They are found by where they are drawn, so this is so
;; as well where a frozen row or column meets one that scrolls, and not when what met there has scrolled away.
(require racket/list "../../drawing/gfx.rkt" "../../drawing/path.rkt" "../../mechanisms/grid-source.rkt")
(provide (struct-out bordered) paint-borders!)

;; A cell with a border, in the part of the grid it is drawn in. xs and ys: the columns and the rows of it that are in view, each a pair of
;; where it begins and how large it is; more than one of a merged cell. first-row? and first-column?: whether it is at the table's edge.
(struct bordered (border part x y w h xs ys first-row? first-column? ground) #:authentic)

;; One line to draw: from `from` on, `long`, along the edge at `at`.
(struct edge (line part down? at from long inside? ground) #:authentic)

;; draw-in: (draw-in part draw) draws in a part's clip. color-of: a line's colour as one that can be drawn.
(define (paint-borders! g cells draw-in color-of)
  (define found (make-hash))
  ;; `first?`: asked for by the cell to the left or above
  (define (ask! line part down? at from long inside? first? ground)
    (when line
      (define key (list down? (exact->inexact at) (exact->inexact from)))
      (define other (hash-ref found key #f))
      (when (or (not other) (let ([d (- (strength line) (strength (edge-line other)))]) (or (> d 0) (and (= d 0) first?))))
        (hash-set! found key (edge line part down? at from long inside? ground)))))
  (for ([b (in-list cells)])
    (define-values (border part ground) (values (bordered-border b) (bordered-part b) (bordered-ground b)))
    (define-values (x y) (values (bordered-x b) (bordered-y b)))
    (for ([s (in-list (bordered-xs b))])
      (ask! (cell-border-top border) part #f y (car s) (cdr s) (bordered-first-row? b) #f ground)
      (ask! (cell-border-bottom border) part #f (+ y (bordered-h b)) (car s) (cdr s) #f #t ground))
    (for ([s (in-list (bordered-ys b))])
      (ask! (cell-border-left border) part #t x (car s) (cdr s) (bordered-first-column? b) #f ground)
      (ask! (cell-border-right border) part #t (+ x (bordered-w b)) (car s) (cdr s) #f #t ground)))
  ;; the stronger ones last, over the others where they meet; and in one order, whatever the hash's is
  (define edges (sort (hash-values found) edge<?))
  (for ([group (in-list (group-by edge-part edges))])
    (draw-in (edge-part (car group)) (lambda () (for ([e (in-list group)]) (draw-edge! g e (color-of (cell-line-color (edge-line e)))))))))

(define (edge<? a b)
  (define (order e) (list (strength (edge-line e)) (if (edge-down? e) 1 0) (edge-at e) (edge-from e)))
  (let loop ([a (order a)] [b (order b)])
    (and (pair? a) (or (< (car a) (car b)) (and (= (car a) (car b)) (loop (cdr a) (cdr b)))))))
;; two thin lines and what is between them need three pixels
(define (thick line) (if (eq? (cell-line-kind line) 'double) (max 3 (cell-line-width line)) (cell-line-width line)))
(define (strength line) (+ (* 10 (thick line)) (case (cell-line-kind line) [(double) 3/1000] [(solid) 2/1000] [(dashed) 1/1000] [else 0])))

(define (box x y w h) `((move ,x ,y) (line ,(+ x w) ,y) (line ,(+ x w) ,(+ y h)) (line ,x ,(+ y h)) (close)))
(define (draw-edge! g e color)
  (define line (edge-line e))
  (define w (thick line))
  (define before (if (edge-inside? e) 0 (max 1 (floor (/ (+ w 1) 2)))))
  (define at (- (edge-at e) before))
  (define-values (from long) (values (edge-from e) (edge-long e)))
  ;; from the corner's grid line to the next one's
  (define (rect! paint across thick from long)
    (if (edge-down? e) (fill-rect! g paint across from thick long) (fill-rect! g paint from across long thick)))
  (define (dashes! dash gap)
    (define n (max 1 (round (/ long (+ dash gap)))))      ; whole ones for each cell, so that they stay in place as the grid scrolls
    (define step (/ long n))
    (fill-path! g color
                (path (append* (for/list ([i (in-range n)])
                                 (define a (+ from -1 (round (* i step))))
                                 (if (edge-down? e) (box at a w dash) (box a at dash w)))))
                0 0))
  (define-values (start whole) (values (- from (max 1 before)) (+ long (max w 1))))
  (case (cell-line-kind line)
    [(solid) (rect! color at w start whole)]
    [(double)
     (when (edge-ground e) (rect! (edge-ground e) at w from long))
     (rect! color at (/ w 3) start whole)
     (rect! color (+ at (* 2/3 w)) (/ w 3) start whole)]
    [(dashed) (dashes! (* 3 (max 1 w)) (* 2 (max 1 w)))]
    [(dotted) (dashes! w (max 2 w))]))
