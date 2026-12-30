#lang racket/base
;; Which part of the ground under a display list can be seen (layer 0): the rest is filled over by the first things the list draws, as a list or a
;; table that fills its window does. To fill all of a large window takes some 2.5 ms where the processor draws, and nobody sees it.
;;
;;   (ground-to-fill ops area)  -> rectangles of area, apart from each other, outside which ops leaves nothing of what was there
;;
;; Only opaque fills that nothing but other fills comes before count: what else is drawn, as glass, may take up what is under it.
(require "../base/contract.rkt" racket/match "../base/geom.rkt" "color.rkt")
(provide (contract-out [ground-to-fill (-> list? rect? (listof rect?))]))

(define most-looked-at 30)     ; operations: what covers the ground is among the first, or the search costs more than it saves

(define (ground-to-fill ops area)
  (define left most-looked-at)
  (define half (/ (* (rect-w area) (rect-h area)) 2))
  ;; -> the rectangle that ops fill, one of at least half of area; #t: only fills came so far; #f: something else did
  (define (cover ops dx dy clip)
    (let loop ([ops ops])
      (cond
        [(null? ops) #t]
        [(zero? left) #f]
        [else
         (set! left (sub1 left))
         (define found
           (match (car ops)
             [(vector 'translate x y inner) (cover inner (+ dx x) (+ dy y) clip)]
             [(vector 'clip x y w h inner)
              (define seen (rect-intersect clip (rect (+ dx x) (+ dy y) w h)))
              (or (rect-empty? seen) (cover inner dx dy seen))]
             [(vector 'fill-rect paint x y w h) (filled paint (+ dx x) (+ dy y) w h 0 clip)]
             [(vector 'fill-rounded-rect paint x y w h radius) (filled paint (+ dx x) (+ dy y) w h (if (negative? radius) (min w h) radius) clip)]
             [_ #f]))
         (if (eq? found #t) (loop (cdr ops)) found)])))
  ;; What is certainly filled: without the bands that round corners are in, and a unit in from each edge but area's own, since an edge may be
  ;; smoothed, or go to one pixel or the next
  (define (filled paint x y w h radius clip)
    (define seen (rect-intersect clip (rect x (+ y radius) w (max 0 (- h (* 2 radius))))))
    (define (from v edge) (if (<= v edge) edge (add1 (ceiling v))))
    (define (to v edge) (if (>= v edge) edge (sub1 (floor v))))
    (define x0 (from (rect-x seen) (rect-x area))) (define y0 (from (rect-y seen) (rect-y area)))
    (define wide (- (to (rect-right seen) (rect-right area)) x0)) (define high (- (to (rect-bottom seen) (rect-bottom area)) y0))
    (if (and (opaque? paint) (> wide 0) (> high 0) (>= (* wide high) half)) (rect x0 y0 wide high) #t))
  (define found (cover ops 0 0 area))
  (if (rect? found) (around area found) (list area)))

(define (opaque? paint) (and (or (string? paint) (rgba? paint)) (= 1 (rgba-alpha (parse-color paint)))))

;; area without inner, which is in it
(define (around area inner)
  (define-values (x y right bottom) (values (rect-x area) (rect-y area) (rect-right area) (rect-bottom area)))
  (for/list ([r (in-list (list (rect x y (rect-w area) (- (rect-y inner) y))
                               (rect x (rect-bottom inner) (rect-w area) (- bottom (rect-bottom inner)))
                               (rect x (rect-y inner) (- (rect-x inner) x) (rect-h inner))
                               (rect (rect-right inner) (rect-y inner) (- right (rect-right inner)) (rect-h inner))))]
             #:unless (rect-empty? r))
    r))
