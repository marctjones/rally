#lang racket/base
;; Transitions as data (layer 0; docs/DESIGN.md §6, "Motion"; rally #32): which properties of a look take time to
;; change, for how long, along what curve, and what is between two values. Pure. What an element shows while it
;; changes is moving.rkt's.
;;
;;   (transition 'motion-fast)                                every property, in the theme's 'motion-fast ms
;;   (transition 80 #:of '(background border) #:easing 'linear)   these two, in 80 ms
;;       An element style's rule says it: [background 'control transition (transition 'motion-fast)]. The value is
;;       one, or a list of which the first that covers a property counts
;;   (transition-for spec name)   the one of a rule's value that covers name, or #f
;;   (ease easing t)              how far along a change is at the fraction t of its time
;;       easing: 'decelerate (fast, then slow: what a control does that answers a person), 'linear, a
;;       cubic-bezier of an application's own, whose points are CSS's, or a function from that fraction to how far along
;;   (spring #:bounce b)          such a function: goes there as a weight on a spring does, past the end and back when b is over 0
;;   (easing-span easing)         how many times a transition's duration the change takes: 1, but a spring settles after it
;;   (mixable? a b)  (interpolate a b t)   numbers; colours and gradients (paint.rkt); shadows, one or a list; lists of filters
;;       (effect.rkt), where one the other list has no like of goes to or comes from doing nothing. #f is no
;;       colour and no shadow, so either comes out of nothing. What cannot be mixed (a font, two gradients that run
;;       different ways) is b at once. A struct of a package's own mixes when it has prop:interpolate, (a b t) -> what is between
;;   A transition covers 'place, 'arrive and 'leave (root.rkt: where an element is, its coming and its going) only by name
(require racket/list racket/math "../base/contract.rkt" "color.rkt" "effect.rkt" "oklab.rkt" "paint.rkt")
(define fraction/c (real-in 0 1))
(provide
 (contract-out
  [rename make-transition transition
          (->* ((or/c symbol? (>=/c 0))) (#:of (or/c #t (listof symbol?)) #:easing easing/c) transition?)]
  [transition? (-> any/c boolean?)]
  [transition-duration (-> transition? (or/c symbol? (>=/c 0)))]
  [transition-of (-> transition? (or/c #t (listof symbol?)))]
  [transition-easing (-> transition? easing/c)]
  [transition-value/c flat-contract?]
  [transition-for (-> transition-value/c symbol? (or/c #f transition?))]
  [easing/c flat-contract?]
  [struct cubic-bezier ([x1 fraction/c] [y1 real?] [x2 fraction/c] [y2 real?])]
  [ease (-> easing/c fraction/c real?)]
  [spring (->* () (#:bounce (real-in 0 9/10)) easing/c)]
  [easing-span (-> easing/c (>=/c 1))]
  [prop:interpolate (struct-type-property/c (-> any/c any/c real? any/c))]
  [mixable? (-> any/c any/c boolean?)]
  [interpolate (-> any/c any/c real? any/c)]))

(struct transition (duration of easing) #:transparent)
(struct cubic-bezier (x1 y1 x2 y2) #:transparent)
(define easing/c (or/c 'linear 'decelerate cubic-bezier? (lambda (v) (and (procedure? v) (procedure-arity-includes? v 1)))))
(define transition-value/c (or/c #f transition? (listof transition?)))

(define (make-transition duration #:of [of #t] #:easing [easing 'decelerate]) (transition duration of easing))

(define (transition-for spec name)
  (define (covers t)
    (define of (transition-of t))
    (and (if (eq? of #t) (not (memq name '(place arrive leave))) (memq name of)) t))
  (cond [(not spec) #f] [(transition? spec) (covers spec)] [else (ormap covers spec)]))

;; ---- easing -----------------------------------------------------------------------------------------

(define decelerate (cubic-bezier 0 0 0 1))

(define (ease easing t)
  (cond
    [(or (eq? easing 'linear) (<= t 0) (>= t 1)) t]
    [(procedure? easing) (easing t)]
    [else
     (define c (if (eq? easing 'decelerate) decelerate easing))
     ;; the curve gives x and y by a parameter; x only grows with it, so halving finds the one for x = t
     (define (at p1 p2 s)
       (define r (- 1.0 s))
       (+ (* 3 r r s p1) (* 3 r s s p2) (* s s s)))
     (define s
       (for/fold ([lo 0.0] [hi 1.0] #:result (/ (+ lo hi) 2)) ([_ (in-range 20)])
         (define mid (/ (+ lo hi) 2))
         (if (< (at (cubic-bezier-x1 c) (cubic-bezier-x2 c) mid) t) (values mid hi) (values lo mid))))
     (at (cubic-bezier-y1 c) (cubic-bezier-y2 c) s)]))

;; A weight on a spring, let go at 0 with 1 as its rest. The transition's duration is once to and fro of the undamped
;; spring, about when it is first there; damping is 1 - bounce of what keeps it from going past. It is a function of the
;; fraction of its settling time, `span` durations, after which it stays within a thousandth of the end. A struct, so that two
;; springs with one bounce are equal, as are the styles they are in.
(struct spring-easing (bounce span) #:transparent
  #:property prop:procedure (lambda (s t) (spring-at (spring-easing-bounce s) (* t (spring-easing-span s)))))
(define (spring #:bounce [bounce 0])
  (define steps 100)     ; a duration
  (define last-off (for/first ([i (in-range (* 20 steps) 0 -1)] #:when (> (abs (- 1 (spring-at bounce (/ i steps)))) 1/1000)) i))
  (spring-easing bounce (/ (add1 last-off) steps)))
(define (spring-at bounce durations)
  (define damping (- 1.0 bounce))
  (define x (* 2 pi durations))
  (define fading (exp (- (* damping x))))
  (- 1 (if (< damping 1)
           (let ([w (sqrt (- 1 (* damping damping)))]) (* fading (+ (cos (* w x)) (* (/ damping w) (sin (* w x))))))
           (* fading (+ 1 x)))))
(define (easing-span e) (if (spring-easing? e) (spring-easing-span e) 1))

;; ---- between two values -----------------------------------------------------------------------------

(define (colour? v)
  (or (rgba? v) (color-string? v)))
(define (paint? v) (or (colour? v) (and (gradient? v) (paint/c v))))
(define (shadows? v) (or (and (shadow? v) (shadows/c (list v))) (shadows/c v)))
(define (mixable? a b)
  (define (both? kind?) (and (or a b) (or (not a) (kind? a)) (or (not b) (kind? b))))
  (or (and (rational? a) (rational? b))
      (and (mixer? a) (mixer? b) (eq? (mixer-of a) (mixer-of b)))
      (and (both? paint?) (or (not (gradient? a)) (not (gradient? b)) (same-course? a b)))
      (both? shadows?)
      (both? filters?)))
(define-values (prop:interpolate mixer? mixer-of) (make-struct-type-property 'interpolate))
(define (filters? v) (and (list? v) (andmap filter-value? v)))

;; t may be a little outside 0 to 1, where a curve goes past its end and comes back.
(define (interpolate a b t)
  (cond
    [(or (= t 1) (not (mixable? a b))) b]
    [(= t 0) a]
    [(real? a) (mix a b t)]
    [(mixer? a) ((mixer-of a) a b t)]
    [(ormap (lambda (v) (and (pair? v) (filter-value? (car v)))) (list a b)) (mix-filters (or a '()) (or b '()) t)]
    [(or (gradient? a) (gradient? b)) (mix-gradients a b (max 0 (min 1 t)))]
    [(and (shadow? a) (shadow? b)) (mix-shadow a b t)]
    [(ormap (lambda (v) (or (shadow? v) (list? v))) (list a b)) (mix-shadows (as-list a) (as-list b) t)]
    [else (mix-colours a b t)]))
(define (mix a b t) (+ a (* t (- b a))))
(define (as-list v) (cond [(not v) '()] [(list? v) v] [else (list v)]))

;; Mixed as they show: a colour counts by its alpha, so one that fades keeps its hue.
(define (mix-colours a b t)
  (define ca (parse-color (or a b))) (define cb (parse-color (or b a)))
  (define aa (if a (rgba-alpha ca) 0.0)) (define ab (if b (rgba-alpha cb) 0.0))
  (define (unit x) (max 0.0 (min 1.0 (exact->inexact x))))
  (define alpha (unit (mix aa ab t)))
  (define (channel x y)
    (if (zero? alpha)
        x
        (max 0 (min 255 (exact-round (/ (+ (* (- 1 t) aa x) (* t ab y)) alpha))))))
  (rgba (channel (rgba-red ca) (rgba-red cb)) (channel (rgba-green ca) (rgba-green cb))
        (channel (rgba-blue ca) (rgba-blue cb)) alpha))

;; Whether two gradients run alike, so that one can turn into the other colour by colour.
(define (same-course? a b)
  (and (eq? (gradient-units a) (gradient-units b))
       (eq? (gradient-spread a) (gradient-spread b))
       (eq? (gradient-mix a) (gradient-mix b))
       (cond [(and (linear-gradient? a) (linear-gradient? b))
              (or (and (linear-gradient-to a) (linear-gradient-to b) #t)
                  (and (eq? (linear-gradient-from a) (linear-gradient-from b))
                       (eq? (not (linear-gradient-length a)) (not (linear-gradient-length b)))))]
             [else (or (and (radial-gradient? a) (radial-gradient? b)) (and (sweep-gradient? a) (sweep-gradient? b)))])))
;; At least one is a gradient. A colour, or none, beside it is that all along it.
(define (mix-gradients a b t)
  (define ga (if (gradient? a) a b)) (define gb (if (gradient? b) b a))
  (define (places v) (if (gradient? v) (map car (gradient-stops v)) '()))
  (define (at v p) (if (gradient? v) (colour-at v p) v))
  (define stops
    (cond
      [(and (gradient? a) (gradient? b) (= (length (places a)) (length (places b))))
       (for/list ([s (in-list (gradient-stops a))] [r (in-list (gradient-stops b))])
         (cons (mix (car s) (car r) t) (mix-colours (cdr s) (cdr r) t)))]
      [else
       (for/list ([p (in-list (sort (remove-duplicates (append (places a) (places b)) =) <))])
         (cons p (mix-colours (at a p) (at b p) t)))]))
  (cond
    [(linear-gradient? ga)
     (define n (linear-gradient-length ga))
     (define to (linear-gradient-to ga))
     (linear-gradient stops #:from (if to (mix-pairs (linear-gradient-from ga) (linear-gradient-from gb) t) (linear-gradient-from ga))
                      #:to (and to (mix-pairs to (linear-gradient-to gb) t))
                      #:length (and n (mix n (linear-gradient-length gb) t)) #:units (gradient-units ga) #:spread (gradient-spread ga) #:mix (gradient-mix ga))]
    [(sweep-gradient? ga)
     (sweep-gradient stops #:center (mix-pairs (sweep-gradient-center ga) (sweep-gradient-center gb) t)
                     #:rotate (mix (sweep-gradient-rotation ga) (sweep-gradient-rotation gb) t) #:units (gradient-units ga) #:mix (gradient-mix ga))]
    [else
     (define r (radial-gradient-radius ga)) (define s (radial-gradient-radius gb))
     (define (focus g) (or (radial-gradient-focus g) (radial-gradient-center g)))
     (radial-gradient stops #:center (mix-pairs (radial-gradient-center ga) (radial-gradient-center gb) t)
                      ;; one radius is of the longer side, a pair of each, so the one cannot turn into the other: it is the second's at once
                      #:radius (cond [(and (pair? r) (pair? s)) (mix-pairs r s t)] [(or (pair? r) (pair? s)) s] [else (mix r s t)])
                      #:focus (and (or (radial-gradient-focus ga) (radial-gradient-focus gb)) (mix-pairs (focus ga) (focus gb) t))
                      #:rotate (mix (radial-gradient-rotation ga) (radial-gradient-rotation gb) t)
                      #:units (gradient-units ga) #:spread (gradient-spread ga) #:mix (gradient-mix ga))]))
(define (mix-pairs p q t) (cons (mix (car p) (car q) t) (mix (cdr p) (cdr q) t)))
(define (colour-at g p)
  (define stops (gradient-stops g))
  (define between (if (eq? (gradient-mix g) 'oklab) oklab-between mix-colours))
  (define after (memf (lambda (s) (>= (car s) p)) stops))
  (define before (for/last ([s (in-list stops)] #:when (<= (car s) p)) s))
  (cond [(not after) (cdr before)]
        [(or (not before) (= (caar after) p)) (cdar after)]
        [else (between (cdr before) (cdar after) (/ (- p (car before)) (- (caar after) (car before))))]))

;; Shadow by shadow, the nearest first; one that the other list has no fellow for fades where it is.
(define (mix-shadows as bs t)
  (define n (max (length as) (length bs)))
  (define (padded l) (append l (build-list (- n (length l)) (lambda (_) #f))))
  (for/list ([a (in-list (padded as))] [b (in-list (padded bs))])
    (mix-shadow (or a (unseen b)) (or b (unseen a)) t)))
(define (unseen s)
  (shadow #:x (shadow-x s) #:y (shadow-y s) #:blur (shadow-blur s) #:spread (shadow-spread s) #:color (mix-colours (shadow-color s) #f 1)))
(define (mix-shadow a b t)
  (define (between of) (mix (of a) (of b) t))
  (shadow #:x (between shadow-x) #:y (between shadow-y) #:blur (max 0 (between shadow-blur)) #:spread (between shadow-spread)
          #:color (mix-colours (shadow-color a) (shadow-color b) t)))
;; Filter by filter while the two lists go alike, the longer one's rest against doing nothing; else all of the one goes
;; while all of the other comes.
(define (mix-filters as bs t)
  (define-values (from to)
    (if (for/and ([a (in-list as)] [b (in-list bs)]) (filter-alike? a b))
        (let ([padded (lambda (these those) (append these (map filter-at-rest (drop those (min (length these) (length those))))))])
          (values (padded as bs) (padded bs as)))
        (values (append as (map filter-at-rest bs)) (append (map filter-at-rest as) bs))))
  (map (lambda (a b) (mix-filter a b t)) from to))
(define (mix-filter a b t)
  (define (between of) (mix (of a) (of b) t))
  (define (origin of) (cons (mix (car (of a)) (car (of b)) t) (mix (cdr (of a)) (cdr (of b)) t)))
  (define (unit v) (max 0 (min 1 v)))
  (cond
    [(blur-filter? a) (blur-filter (max 0 (between blur-filter-sigma)))]
    [(saturate-filter? a) (saturate-filter (max 0 (between saturate-filter-amount)))]
    [(fade-filter? a) (fade-filter (unit (between fade-filter-opacity)))]
    [(shift-filter? a) (shift-filter (between shift-filter-x) (between shift-filter-y))]
    [(scale-filter? a) (scale-filter (between scale-filter-x) (between scale-filter-y) #:origin (origin scale-filter-origin))]
    [(rotate-filter? a) (rotate-filter (between rotate-filter-degrees) #:origin (origin rotate-filter-origin))]
    ;; a role has no colour until a theme gives it one, which the root sees to before it asks
    [(or (symbol? (tint-filter-color a)) (symbol? (tint-filter-color b))) (tint-filter (tint-filter-color b) (unit (between tint-filter-amount)))]
    [else (tint-filter (mix-colours (faded (tint-filter-color a) (tint-filter-amount a)) (faded (tint-filter-color b) (tint-filter-amount b)) t))]))
(define (faded color amount)
  (define c (parse-color color))
  (rgba (rgba-red c) (rgba-green c) (rgba-blue c) (* amount (rgba-alpha c))))
