#lang racket/base
;; The borders of cells (rally #484): the lines that a cell-style asks for along a cell's edges, over the grid's own. Loaded for the first cell that has one.
;;
;; A grid line is the last pixel of the cell before it, and a border of one pixel is in its place; a wider one goes over the edge to both sides.
;; At the table's own left and top edge there is no cell before, and a border is inside.
;; Two neighbours may each ask for a line at the edge between them. The wider one shows, of two as wide a double one, and else that of the cell
;; on the left or above; it is drawn once. They are found by where they are drawn, so this is so as well where a frozen row or column meets one that scrolls,
;; and not when what met there has scrolled away.
;;
;; A double line (rally #623) is two, with a gap between them that shows what is under the cell and not the grid's line. Where double lines
;; meet, each of the two runs on along the outside and ends at the near one of a line that goes off on its side, so that no line crosses a gap.
(require racket/list (only-in racket/math exact-round) "../../drawing/gfx.rkt" "../../drawing/path.rkt" "../../mechanisms/grid-source.rkt"
         (only-in "styled.rkt" bordered-border bordered-part bordered-x bordered-y bordered-w bordered-h bordered-xs bordered-ys bordered-row bordered-column))
(provide paint-borders!)

;; One line to draw, `wide` across: from `from` on, `long`, along the edge at `at`.
;; cell: that asked for it, a bordered.
(struct edge (line wide part down? at from long inside? cell) #:authentic)
(define (double? e) (eq? (cell-line-kind (edge-line e)) 'double))
(define least-double 3)

;; draw-in: (draw-in part draw) draws in a part's clip. said-width and color-of: a line's, the theme's where it names none.
;; ground!: draws what is under a cell, a bordered, in a box.
(define (paint-borders! g cells draw-in said-width color-of ground!)
  (define (width-of line) (if (eq? (cell-line-kind line) 'double) (max least-double (if (cell-line-width line) (exact-round (cell-line-width line)) 0)) (said-width line)))
  (define found (make-hash))
  ;; `first?`: asked for by the cell to the left or above
  (define (ask! line b part down? at from long inside? first?)
    (when line
      (define wide (width-of line))
      (define key (list down? (exact->inexact at) (exact->inexact from)))
      (define other (hash-ref found key #f))
      (define new (edge line wide part down? at from long inside? b))
      (when (or (not other) (> wide (edge-wide other))
                (and (= wide (edge-wide other)) (if (eq? (double? new) (double? other)) first? (double? new))))
        (hash-set! found key new))))
  (for ([b (in-list cells)])
    (define-values (border part) (values (bordered-border b) (bordered-part b)))
    (define-values (x y) (values (bordered-x b) (bordered-y b)))
    (for ([s (in-list (bordered-xs b))])
      (ask! (cell-border-top border) b part #f y (car s) (cdr s) (zero? (bordered-row b)) #f)
      (ask! (cell-border-bottom border) b part #f (+ y (bordered-h b)) (car s) (cdr s) #f #t))
    (for ([s (in-list (bordered-ys b))])
      (ask! (cell-border-left border) b part #t x (car s) (cdr s) (zero? (bordered-column b)) #f)
      (ask! (cell-border-right border) b part #t (+ x (bordered-w b)) (car s) (cdr s) #f #t)))
  ;; the wider ones last, over the others where they meet; and in one order, whatever the hash's is
  (define-values (doubles singles) (partition double? (sort (hash-values found) edge<?)))
  (define widest (for/fold ([w 0]) ([e (in-list doubles)]) (max w (edge-wide e))))
  (define-values (under over) (partition (lambda (e) (< (edge-wide e) widest)) singles))
  (define (draw! edges draw-one)
    (for ([group (in-list (group-by edge-part edges))])
      (draw-in (edge-part (car group)) (lambda () (for ([e (in-list group)]) (draw-one e))))))
  (define (single! e) (draw-edge! g e (color-of (edge-line e))))
  (draw! under single!)
  (unless (null? doubles)
    (define meeting (meetings doubles))
    (draw! doubles (lambda (e) (draw-gap! g e ground!)))
    (draw! doubles (lambda (e) (draw-double! g e meeting (color-of (edge-line e))))))
  (draw! over single!))

;; ---- double lines -------------------------------------------------------------------------------------

;; Where each ends: (list x y way) -> the edge that goes from that corner of cells 'right, 'left, 'down or 'up.
(define (meetings edges)
  (define h (make-hash))
  (define (corner e end) (let ([along (exact->inexact end)] [at (exact->inexact (edge-at e))]) (if (edge-down? e) (list at along) (list along at))))
  (for ([e (in-list edges)])
    (hash-set! h (append (corner e (edge-from e)) (list (if (edge-down? e) 'down 'right))) e)
    (hash-set! h (append (corner e (+ (edge-from e) (edge-long e))) (list (if (edge-down? e) 'up 'left))) e))
  (lambda (e end way) (hash-ref h (append (corner e end) (list way)) #f)))
(define (before e) (if (edge-inside? e) 0 (max 1 (floor (/ (+ (edge-wide e) 1) 2)))))
;; Where it begins across itself, and how wide each of its two lines is.
(define (start-across e) (- (edge-at e) (before e)))
(define (one-of-two e) (max 1 (exact-round (/ (edge-wide e) 3))))
(define (bar! g color e across wide from to)
  (when (> to from) (if (edge-down? e) (fill-rect! g color across from wide (- to from)) (fill-rect! g color from across (- to from) wide))))

;; It clears the corners too, which the lines that go through them are then drawn over.
(define (draw-gap! g e ground!)
  (define-values (w one) (values (edge-wide e) (one-of-two e)))
  (define from (- (edge-from e) (before e)))
  (define across (+ (start-across e) one))
  (define-values (x y gw gh) (if (edge-down? e) (values across from (- w (* 2 one)) (+ (edge-long e) w)) (values from across (+ (edge-long e) w) (- w (* 2 one)))))
  (ground! (edge-cell e) x y gw gh))
(define (draw-double! g e meeting color)
  (define-values (w one) (values (edge-wide e) (one-of-two e)))
  (define-values (from to) (values (edge-from e) (+ (edge-from e) (edge-long e))))
  (for ([way (in-list (if (edge-down? e) '(left right) '(up down)))] [across (in-list (list (start-across e) (+ (start-across e) (- w one))))])
    ;; the double lines that go off at each end on the side of this one of the two
    (define-values (a b) (values (meeting e from way) (meeting e to way)))
    (bar! g color e across one
          (if a (+ (start-across a) (- (edge-wide a) (one-of-two a))) (- from (before e)))
          (if b (+ (start-across b) (one-of-two b)) (+ (- to (before e)) w)))))

;; ---- single lines -------------------------------------------------------------------------------------

(define (edge<? a b)
  (define (order e) (list (edge-wide e) (if (edge-down? e) 1 0) (edge-at e) (edge-from e)))
  (let loop ([a (order a)] [b (order b)])
    (and (pair? a) (or (< (car a) (car b)) (and (= (car a) (car b)) (loop (cdr a) (cdr b)))))))

(define (box x y w h) `((move ,x ,y) (line ,(+ x w) ,y) (line ,(+ x w) ,(+ y h)) (line ,x ,(+ y h)) (close)))
(define (draw-edge! g e color)
  (define w (edge-wide e))
  (define at (start-across e))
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
    [(solid) (define-values (start whole) (values (- from (max 1 (before e))) (+ long (max w 1))))
             (if (edge-down? e) (fill-rect! g color at start w whole) (fill-rect! g color start at whole w))]
    [(dashed) (dashes! (* 3 (max 1 w)) (* 2 (max 1 w)))]
    [(dotted) (dashes! w (max 2 w))]))
