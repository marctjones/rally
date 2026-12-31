#lang racket/base
;; What differs between two display lists of one element, as rectangles (layer 0; docs/DESIGN.md §6 "Drawing", rally
;; #183). An element whose painter draws many things that change apart (a text's rows) is not damaged whole when it is
;; marked for paint: the root compares what it draws now with what it drew last and damages where the two differ.
;;
;;   (display-difference was now area)  -> rectangles, in the element's coordinates, inside area
;;
;; Outside the rectangles both lists draw the same, because an operation is passed over only when the other list has
;; the same one at the same place in its order. Operations are paired from the start, and from the end when one list is
;; longer. Two clips, two translations or two scales that are alike are compared by what is in them. An operation that does not
;; say where it draws (a text layout, a path) counts as all of the clip it is in, so a painter that gives each part its
;; own clip gets damage no larger than the parts that changed. Once that is all of a clip, the rest in it is not compared.
(require "../base/contract.rkt" racket/flonum racket/list racket/match "../base/geom.rkt" (only-in "paint.rkt" shadow-reach))
(provide (contract-out [display-difference (-> list? list? rect? (listof rect?))]
                       [same-drawing? (-> list? list? boolean?)]))

(define (display-difference was now area)
  ;; dx, dy: where the lists' origin is in area's coordinates. clip: what the groups around them leave
  (define (compare was now dx dy clip)
    (define-values (a b) (if (= (length was) (length now)) (values was now) (unpaired was now)))
    (if (= (length a) (length b))
        (gather clip (lambda (p q) (compare-one p q dx dy clip)) a b)
        (gather clip (lambda (op) (places-of op dx dy clip)) (append a b))))
  (define (compare-one p q dx dy clip)
    (match* (p q)
      [(_ _) #:when (eq? p q) '()]
      [((vector 'clip x y w h in-p) (vector 'clip x y w h in-q))
       (define inner (rect-intersect clip (rect (+ x dx) (+ y dy) w h)))
       (if (rect-empty? inner) '() (compare in-p in-q dx dy inner))]
      [((vector 'opacity a x y w h in-p) (vector 'opacity a x y w h in-q))
       (define inner (rect-intersect clip (rect (+ x dx) (+ y dy) w h)))
       (if (rect-empty? inner) '() (compare in-p in-q dx dy inner))]
      [((vector 'blend m x y w h in-p) (vector 'blend m x y w h in-q))
       (define inner (rect-intersect clip (rect (+ x dx) (+ y dy) w h)))
       (if (rect-empty? inner) '() (compare in-p in-q dx dy inner))]
      [((vector 'mask by x y w h m in-p) (vector 'mask by x y w h n in-q)) #:when (same-list? m n)
       (define inner (rect-intersect clip (rect (+ x dx) (+ y dy) w h)))
       (if (rect-empty? inner) '() (compare in-p in-q dx dy inner))]
      [((vector 'translate x y in-p) (vector 'translate x y in-q)) (compare in-p in-q (+ dx x) (+ dy y) clip)]
      ;; a scale alone: compared in its own places, and put where it draws them
      [((vector 'transform x y 0 (? positive? sx) (? positive? sy) in-p) (vector 'transform x y 0 sx sy in-q))
       (define-values (ox oy) (values (+ dx (* x (- 1 sx))) (+ dy (* y (- 1 sy)))))
       (define room (rect (/ (- (rect-x clip) ox) sx) (/ (- (rect-y clip) oy) sy) (/ (rect-w clip) sx) (/ (rect-h clip) sy)))
       (for*/list ([r (in-list (compare in-p in-q 0 0 room))]
                   [on (in-list (inside (rect (* sx (rect-x r)) (* sy (rect-y r)) (* sx (rect-w r)) (* sy (rect-h r))) 0 ox oy clip))])
         on)]
      [(_ _) (if (same? p q) '() (places (list p q) dx dy clip))]))
  ;; where the operations draw
  (define (places ops dx dy clip) (gather clip (lambda (op) (places-of op dx dy clip)) ops))
  (define (places-of op dx dy clip)
    (match op
      [(vector 'clip x y w h _) (inside (rect x y w h) 0 dx dy clip)]
      [(or (vector 'opacity _ x y w h _) (vector 'blend _ x y w h _) (vector 'mask _ x y w h _ _)) (inside (rect x y w h) 1 dx dy clip)]
      [(vector 'shadow shadows x y w h _)
       (define-values (l t r b) (shadow-reach shadows))
       (inside (rect (- x l) (- y t) (+ l w r) (+ t h b)) 1 dx dy clip)]
      [(vector 'translate x y inner) (places inner (+ dx x) (+ dy y) clip)]
      [(or (vector 'fill-rect _ x y w h) (vector 'fill-rounded-rect _ x y w h _) (vector 'image-scaled _ x y w h))
       (inside (rect x y w h) 1 dx dy clip)]
      [(or (vector 'stroke-rect _ width x y w h) (vector 'stroke-rounded-rect _ width x y w h _))
       (inside (rect x y w h) (add1 width) dx dy clip)]
      [(vector 'stroke-line _ width x0 y0 x1 y1 _ ...)
       (inside (rect (min x0 x1) (min y0 y1) (abs (- x1 x0)) (abs (- y1 y0))) (add1 width) dx dy clip)]
      [(vector 'points _ size _ places) (inside (box-round places) (add1 (/ size 2)) dx dy clip)]
      [(vector 'triangles places _ _) (inside (box-round places) 1 dx dy clip)]
      [(vector 'corners _ _ _ _ a b c d _) (inside (box-round (for*/flvector ([p (in-list (list a b c d))] [v (in-list (list (car p) (cdr p)))]) (real->double-flonum v))) 1 dx dy clip)]
      [(vector 'smoothing _) (list clip)]   ; holds for all that is drawn after it in this clip
      [_ (list clip)]))
  (remove-duplicates (compare was now 0 0 area)))
;; All the rectangles that f gives for the operations of a list, or of two side by side; the clip alone as soon as one of them is all of it.
(define gather
  (case-lambda
    [(clip f ops)
     (let loop ([ops ops] [found '()])
       (if (null? ops) (reverse found)
           (let ([more (f (car ops))]) (if (memq clip more) (list clip) (loop (cdr ops) (append (reverse more) found))))))]
    [(clip f as bs)
     (let loop ([as as] [bs bs] [found '()])
       (if (null? as) (reverse found)
           (let ([more (f (car as) (car bs))]) (if (memq clip more) (list clip) (loop (cdr as) (cdr bs) (append (reverse more) found))))))]))

;; The box round places, x and y in turn.
(define (box-round places)
  (define n (flvector-length places))
  (cond [(zero? n) (rect 0 0 0 0)]
        [else
         (define-values (x0 y0) (values (flvector-ref places 0) (flvector-ref places 1)))
         (define-values (l t r b)
           (for/fold ([l x0] [t y0] [r x0] [b y0]) ([i (in-range 2 n 2)])
             (define-values (x y) (values (flvector-ref places i) (flvector-ref places (add1 i))))
             (values (flmin l x) (flmin t y) (flmax r x) (flmax b y))))
         (rect l t (- r l) (- b t))]))

;; r grown by margin, for what a fill's or a pen's edge spreads, out to whole points and cut by clip: a list of one or none. The very clip
;; where that is all of it.
(define (inside r margin dx dy clip)
  (define x0 (floor (+ dx (- (rect-x r) margin)))) (define y0 (floor (+ dy (- (rect-y r) margin))))
  (define x1 (ceiling (+ dx (rect-right r) margin))) (define y1 (ceiling (+ dy (rect-bottom r) margin)))
  (define cut (rect-intersect clip (rect x0 y0 (- x1 x0) (- y1 y0))))
  (cond [(rect-empty? cut) '()]
        [(and (= (rect-w cut) (rect-w clip)) (= (rect-h cut) (rect-h clip))) (list clip)]
        [else (list cut)]))

;; What is left of two lists without the operations alike at their starts and at their ends.
(define (unpaired was now)
  (define-values (a b) (without-common-start was now))
  (define-values (c d) (without-common-start (reverse a) (reverse b)))
  (values (reverse c) (reverse d)))
(define (without-common-start a b)
  (if (and (pair? a) (pair? b) (same? (car a) (car b))) (without-common-start (cdr a) (cdr b)) (values a b)))

;; Whether two operations draw the same.
(define (same? p q)
  (match* (p q)
    [(_ _) #:when (eq? p q) #t]
    [((vector 'clip x y w h a) (vector 'clip x y w h b)) (same-list? a b)]
    [((vector 'opacity o x y w h a) (vector 'opacity o x y w h b)) (same-list? a b)]
    [((vector 'blend m x y w h a) (vector 'blend m x y w h b)) (same-list? a b)]
    [((vector 'corners x y w h k l m n a) (vector 'corners x y w h k l m n b)) (same-list? a b)]
    [((vector 'mask by x y w h m a) (vector 'mask by x y w h n b)) (and (same-list? m n) (same-list? a b))]
    [((vector 'translate x y a) (vector 'translate x y b)) (same-list? a b)]
    [((vector 'transform x y r sx sy a) (vector 'transform x y r sx sy b)) (same-list? a b)]
    [(_ _) (equal? p q)]))
;; Whether two lists draw the same, as far as can be told without drawing.
(define (same-drawing? a b) (or (eq? a b) (same-list? a b)))
(define (same-list? a b) (and (= (length a) (length b)) (andmap same? a b)))
