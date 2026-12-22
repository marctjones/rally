#lang racket/base
;; Transitions as data (layer 0; docs/DESIGN.md §6, "Motion"; rally #32): which properties of a look take time to
;; change, for how long, along what curve, and what is between two values. Pure. What an element shows while it
;; changes is moving.rkt's.
;;
;;   (transition 'motion-fast)                                every property, in the theme's 'motion-fast ms
;;   (transition 80 #:of '(background border) #:easing 'linear)   these two, in 80 ms
;;       An element style's rule says it: [background 'control transition (transition 'motion-faster)]. The value is
;;       one, or a list of which the first that covers a property counts
;;   (transition-for spec name)   the one of a rule's value that covers name, or #f
;;   (ease easing t)              how far along a change is at the fraction t of its time
;;       easing: 'linear, 'ease (slow, fast, slow), 'accelerate, 'decelerate (fast, then slow: what a control does
;;       that answers a person) or a cubic-bezier, whose points are CSS's
;;   (mixable? a b)  (interpolate a b t)   numbers and colours; #f is no colour, so a colour comes out of nothing.
;;       What cannot be mixed (a font) is b at once
(require racket/class racket/draw racket/math racket/contract/base "color.rkt")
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
  [mixable? (-> any/c any/c boolean?)]
  [interpolate (-> any/c any/c real? any/c)]))

(struct transition (duration of easing) #:transparent)
(struct cubic-bezier (x1 y1 x2 y2) #:transparent)
(define easing/c (or/c 'linear 'ease 'accelerate 'decelerate cubic-bezier?))
(define transition-value/c (or/c #f transition? (listof transition?)))

(define (make-transition duration #:of [of #t] #:easing [easing 'decelerate]) (transition duration of easing))

(define (transition-for spec name)
  (define (covers t) (and (or (eq? (transition-of t) #t) (memq name (transition-of t))) t))
  (cond [(not spec) #f] [(transition? spec) (covers spec)] [else (ormap covers spec)]))

;; ---- easing -----------------------------------------------------------------------------------------

;; Fluent 2's curves of these names: easy ease, accelerate mid and decelerate mid.
(define curves
  (hasheq 'ease (cubic-bezier 0.33 0 0.67 1) 'accelerate (cubic-bezier 1 0 1 1) 'decelerate (cubic-bezier 0 0 0 1)))

(define (ease easing t)
  (cond
    [(or (eq? easing 'linear) (<= t 0) (>= t 1)) t]
    [else
     (define c (if (symbol? easing) (hash-ref curves easing) easing))
     ;; the curve gives x and y by a parameter; x only grows with it, so halving finds the one for x = t
     (define (at p1 p2 s) (let ([r (- 1.0 s)]) (+ (* 3 r r s p1) (* 3 r s s p2) (* s s s))))
     (define s
       (for/fold ([lo 0.0] [hi 1.0] #:result (/ (+ lo hi) 2)) ([_ (in-range 20)])
         (define mid (/ (+ lo hi) 2))
         (if (< (at (cubic-bezier-x1 c) (cubic-bezier-x2 c) mid) t) (values mid hi) (values lo mid))))
     (at (cubic-bezier-y1 c) (cubic-bezier-y2 c) s)]))

;; ---- between two values -----------------------------------------------------------------------------

(define (colour? v)
  (or (is-a? v color%)
      (and (string? v) (or (regexp-match? #px"^#([0-9A-Fa-f]{2})?[0-9A-Fa-f]{6}$" v) (send the-color-database find-color v)) #t)))
(define (mixable? a b)
  (or (and (rational? a) (rational? b))
      (and (colour? a) (or (not b) (colour? b)))
      (and (not a) (colour? b))))

;; t may be a little outside 0 to 1, where a curve goes past its end and comes back.
(define (interpolate a b t)
  (cond
    [(or (= t 1) (not (mixable? a b))) b]
    [(= t 0) a]
    [(real? a) (+ a (* t (- b a)))]
    [else (mix-colours a b t)]))

;; Mixed as they show: a colour counts by its alpha, so one that fades keeps its hue.
(define (mix-colours a b t)
  (define ca (parse-color (or a b))) (define cb (parse-color (or b a)))
  (define aa (if a (send ca alpha) 0.0)) (define ab (if b (send cb alpha) 0.0))
  (define (unit x) (max 0.0 (min 1.0 (exact->inexact x))))
  (define alpha (unit (+ aa (* t (- ab aa)))))
  (define (channel x y)
    (if (zero? alpha)
        x
        (max 0 (min 255 (exact-round (/ (+ (* (- 1 t) aa x) (* t ab y)) alpha))))))
  (make-color (channel (send ca red) (send cb red)) (channel (send ca green) (send cb green))
              (channel (send ca blue) (send cb blue)) alpha))
