#lang racket/base
;; Filters: what is done to the picture of an element and all in it before it is laid on what is behind (layer 0;
;; docs/DESIGN.md §6 "Paints, shadows and opacity"; rally #358, #263). Values, and arithmetic on them. An element's `effects`
;; property is a list of them, or the name a theme has for one. The vocabulary is closed, so that a display list stays data
;; that any backend can draw and compare; it is open by composition, as named lists in a theme.
;;
;;   (blur sigma)             spread over about three sigma on each side, in logical pixels
;;   (saturate k)             colours k times as strong: 0 is grey, 1 as they are
;;   (tint colour [k])        the colour laid over what is there, k of its own opacity (1). A theme's role may be the colour
;;   (fade opacity)           0 to 1
;;   (shift dx dy)            drawn so far from its place
;;   (scale kx [ky])  (rotate degrees)   about #:origin, a pair of parts of the element's width and height: the middle
;;                            when it is not given. Rotation is clockwise. The pointer finds the element where it is drawn
;;
;; The first four change the picture, in the order given; then the others move it, in theirs. Layout knows of none of it.
;;
;; For the root and the backends:
;;   (filters-opacity fs)     what the fades in fs make together, and (picture-filters fs) the rest that change the picture
;;   (filters-reach fs)       how far the picture may show outside its box, by its blurs
;;   (filters-matrix fs r)    how the others move it, for an element at r: a matrix, or #f for not at all
;;   (matrix-point m x y)  (matrix-inverse m) -> matrix or #f  (matrix-box m r) the box round r where m takes it
;;       A matrix is a vector a b c d e f: x goes to ax + cy + e, y to bx + dy + f
;;   (filter-alike? a b)      whether one can turn into the other by its numbers; (filter-at-rest f) the like of f that does nothing
(require racket/contract/base racket/list racket/math "color.rkt" "geom.rkt")
(define origin/c (cons/c rational? rational?))
(define matrix/c (vectorof real? #:immutable #t #:flat? #t))
(define filters/c (listof (lambda (v) (visual-filter? v))))
(provide
 (contract-out
  [filter-value? (-> any/c boolean?)]
  [struct blur ([sigma (and/c rational? (>=/c 0))])]
  [struct saturate ([amount (and/c rational? (>=/c 0))])]
  [struct fade ([opacity (real-in 0 1)])]
  [struct shift ([x rational?] [y rational?])]
  [rename make-tint tint (->* ((or/c symbol? color/c)) ((real-in 0 1)) tint?)]
  [tint? (-> any/c boolean?)] [tint-color (-> tint? (or/c symbol? color/c))] [tint-amount (-> tint? (real-in 0 1))]
  [rename make-scale scale (->* (rational?) (rational? #:origin origin/c) scale?)]
  [scale? (-> any/c boolean?)] [scale-x (-> scale? rational?)] [scale-y (-> scale? rational?)] [scale-origin (-> scale? origin/c)]
  [rename make-rotate rotate (->* (rational?) (#:origin origin/c) rotate?)]
  [rotate? (-> any/c boolean?)] [rotate-degrees (-> rotate? rational?)] [rotate-origin (-> rotate? origin/c)]
  [filters-opacity (-> filters/c (real-in 0 1))]
  [picture-filters (-> filters/c filters/c)]
  [filters-reach (-> filters/c (>=/c 0))]
  [filters-matrix (-> filters/c rect? (or/c #f matrix/c))]
  [matrix-point (-> matrix/c real? real? (values real? real?))]
  [matrix-inverse (-> matrix/c (or/c #f matrix/c))]
  [matrix-box (-> matrix/c rect? rect?)]
  [filter-alike? (-> filter-value? filter-value? boolean?)]
  [filter-at-rest (-> filter-value? filter-value?)]))

(struct visual-filter () #:transparent)
(struct blur visual-filter (sigma) #:transparent)
(struct saturate visual-filter (amount) #:transparent)
(struct tint visual-filter (color amount) #:transparent)
(struct fade visual-filter (opacity) #:transparent)
(struct mover visual-filter () #:transparent)
(struct shift mover (x y) #:transparent)
(struct scale mover (x y origin) #:transparent)
(struct rotate mover (degrees origin) #:transparent)
(define (filter-value? v) (visual-filter? v))
(define middle '(1/2 . 1/2))
(define (make-tint color [amount 1]) (tint color amount))
(define (make-scale x [y x] #:origin [origin middle]) (scale x y origin))
(define (make-rotate degrees #:origin [origin middle]) (rotate degrees origin))

(define (filters-opacity fs) (for/product ([f (in-list fs)] #:when (fade? f)) (fade-opacity f)))
(define (picture-filters fs) (filter-not (lambda (f) (or (fade? f) (mover? f))) fs))
(define (filters-reach fs) (* 3 (for/sum ([f (in-list fs)] #:when (blur? f)) (blur-sigma f))))

(define (filters-matrix fs r)
  (for/fold ([m #f]) ([f (in-list fs)] #:when (mover? f))
    (define next (matrix-of f r))
    (if m (matrix-then m next) next)))
(define (matrix-of f r)
  ;; a b c d about the point that origin names in r
  (define (about origin a b c d)
    (define x (+ (rect-x r) (* (car origin) (rect-w r)))) (define y (+ (rect-y r) (* (cdr origin) (rect-h r))))
    (vector-immutable a b c d (- x (* a x) (* c y)) (- y (* b x) (* d y))))
  (cond
    [(shift? f) (vector-immutable 1 0 0 1 (shift-x f) (shift-y f))]
    [(scale? f) (about (scale-origin f) (scale-x f) 0 0 (scale-y f))]
    [else
     (define angle (degrees->radians (rotate-degrees f)))
     (about (rotate-origin f) (cos angle) (sin angle) (- (sin angle)) (cos angle))]))
(define (parts m) (vector->values m))
;; first m, then n
(define (matrix-then m n)
  (define-values (a b c d e f) (parts m)) (define-values (A B C D E F) (parts n))
  (vector-immutable (+ (* A a) (* C b)) (+ (* B a) (* D b)) (+ (* A c) (* C d)) (+ (* B c) (* D d))
                    (+ (* A e) (* C f) E) (+ (* B e) (* D f) F)))
(define (matrix-point m x y)
  (define-values (a b c d e f) (parts m))
  (values (+ (* a x) (* c y) e) (+ (* b x) (* d y) f)))
(define (matrix-inverse m)
  (define-values (a b c d e f) (parts m))
  (define by (- (* a d) (* b c)))
  (and (> (abs by) 1e-9)
       (let ([a* (/ d by)] [b* (/ (- b) by)] [c* (/ (- c) by)] [d* (/ a by)])
         (vector-immutable a* b* c* d* (- (+ (* a* e) (* c* f))) (- (+ (* b* e) (* d* f)))))))
(define (matrix-box m r)
  (define-values (xs ys)
    (for*/lists (xs ys) ([x (in-list (list (rect-x r) (rect-right r)))] [y (in-list (list (rect-y r) (rect-bottom r)))]) (matrix-point m x y)))
  (define-values (x y) (values (apply min xs) (apply min ys)))
  (rect x y (- (apply max xs) x) (- (apply max ys) y)))

(define (filter-alike? a b)
  (for/or ([kind? (in-list (list blur? saturate? tint? fade? shift? scale? rotate?))]) (and (kind? a) (kind? b))))
(define (filter-at-rest f)
  (cond [(blur? f) (blur 0)] [(saturate? f) (saturate 1)] [(tint? f) (tint (tint-color f) 0)] [(fade? f) (fade 1)]
        [(shift? f) (shift 0 0)] [(scale? f) (scale 1 1 (scale-origin f))] [else (rotate 0 (rotate-origin f))]))
