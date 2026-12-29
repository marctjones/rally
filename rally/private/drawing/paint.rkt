#lang racket/base
;; Paints and shadows (layer 0; docs/DESIGN.md §6 "Paints, shadows and opacity"): what a shape is filled or outlined with
;; beyond one colour, and what it throws on what is behind it, as immutable values. Nothing here draws: gfx.rkt does.
;;
;;   (linear-gradient stops #:from 'top #:length #f)   from an edge or a corner of the shape it fills, to the other side,
;;                                    or over `length` pixels, whatever the shape's size: a line darker near its bottom
;;   (radial-gradient stops #:center (cons 1/2 1/2) #:radius 1/2)   in fractions of the shape; the radius is one of its
;;                                    longer side
;;       stops: a list of (cons place colour), the places from 0 to 1 and rising. A colour is color.rkt's color/c or a
;;       symbol, a theme's role, which theme.rkt's theme-value turns into its colour
;;   (shadow #:x 0 #:y 0 #:blur 0 #:spread 0 #:color 'shadow)   as in CSS: the blur's standard deviation is half of blur.
;;                                    An elevation is a list of shadows, the nearest first
;;   (pen cap join miter-limit dash offset)   how a stroke's ends and corners are drawn, and what it is broken into (gfx.rkt's
;;                                    strokes). dash: #f, or lengths on and off in turn, an even number of them
;;   paint/c   shadows/c              what a surface draws: colours only, no roles
;;   (resolve-roles v role->colour)   a gradient, a shadow or a list of shadows with its roles as colours
;;   (shadow-reach shadows)           -> how far they show left of, above, right of and below the shape
;; What is between two of them is motion.rkt's interpolate.
(require racket/list racket/math "../base/contract.rkt" "color.rkt")
(define side/c (or/c 'top 'bottom 'left 'right 'top-left 'top-right 'bottom-left 'bottom-right))
(define unit/c (real-in 0 1))
(define ink/c (or/c symbol? color/c))
(define stops/c (and/c (listof (cons/c unit/c ink/c)) pair?
                       (flat-named-contract 'rising-places (lambda (ss) (apply <= 0 (map car ss))))))
(define dim/c (and/c rational? (not/c negative?)))
(define cap/c (or/c 'butt 'round 'square))
(define join/c (or/c 'miter 'round 'bevel))
;; lengths of dashes and of the gaps between them, not all 0
(define dash/c (flat-named-contract '(and/c (listof (>=/c 0)) (not/c (listof 0)))
                                    (lambda (v) (and (list? v) (andmap rational? v) (not (ormap negative? v)) (ormap positive? v)))))
(provide
 (contract-out
  [side/c flat-contract?]
  [stops/c flat-contract?]
  [rename make-linear linear-gradient (->* (stops/c) (#:from side/c #:length (or/c #f (>/c 0))) linear-gradient?)]
  [linear-gradient? (-> any/c boolean?)]
  [linear-gradient-from (-> linear-gradient? side/c)]
  [linear-gradient-length (-> linear-gradient? (or/c #f (>/c 0)))]
  [rename make-radial radial-gradient (->* (stops/c) (#:center (cons/c real? real?) #:radius (>/c 0)) radial-gradient?)]
  [radial-gradient? (-> any/c boolean?)]
  [radial-gradient-center (-> radial-gradient? (cons/c real? real?))]
  [radial-gradient-radius (-> radial-gradient? (>/c 0))]
  [gradient? (-> any/c boolean?)]
  [gradient-stops (-> gradient? stops/c)]
  [rename make-shadow shadow (->* () (#:x rational? #:y rational? #:blur dim/c #:spread rational? #:color ink/c) shadow?)]
  [shadow? (-> any/c boolean?)]
  [shadow-x (-> shadow? rational?)]
  [shadow-y (-> shadow? rational?)]
  [shadow-blur (-> shadow? dim/c)]
  [shadow-spread (-> shadow? rational?)]
  [shadow-color (-> shadow? ink/c)]
  [struct pen ([cap cap/c] [join join/c] [miter-limit (>=/c 1)] [dash (or/c #f dash/c)] [offset rational?])]
  [cap/c flat-contract?]
  [join/c flat-contract?]
  [dash/c flat-contract?]
  [paint/c flat-contract?]
  [shadows/c flat-contract?]
  [resolve-roles (-> (or/c gradient? shadow? (listof shadow?)) (-> symbol? color/c) (or/c gradient? shadow? (listof shadow?)))]
  [shadow-reach (-> (listof shadow?) (values dim/c dim/c dim/c dim/c))]))

;; miter-limit: how many times the width a corner's point may be long before it is cut off.
(struct pen (cap join miter-limit dash offset) #:transparent)

;; A colour that is not a role is an rgba from the start, so two values that say the same are equal.
(define (settled c) (if (symbol? c) c (parse-color c)))

(struct gradient (stops) #:transparent)
(struct linear-gradient gradient (from length) #:transparent)
(struct radial-gradient gradient (center radius) #:transparent)
(define (settle-stops stops) (for/list ([s (in-list stops)]) (cons (car s) (settled (cdr s)))))
(define (make-linear stops #:from [from 'top] #:length [length #f]) (linear-gradient (settle-stops stops) from length))
(define (make-radial stops #:center [center (cons 1/2 1/2)] #:radius [radius 1/2])
  (radial-gradient (settle-stops stops) center radius))
;; g with other stops
(define (with-stops g stops)
  (if (linear-gradient? g)
      (linear-gradient stops (linear-gradient-from g) (linear-gradient-length g))
      (radial-gradient stops (radial-gradient-center g) (radial-gradient-radius g))))

(struct shadow (x y blur spread color) #:transparent)
(define (make-shadow #:x [x 0] #:y [y 0] #:blur [blur 0] #:spread [spread 0] #:color [color 'shadow])
  (shadow x y blur spread (settled color)))

(define paint/c
  (flat-named-contract '(or/c color/c gradient-of-colours?)
                       (lambda (v) (or (color/c v) (and (gradient? v) (not (ormap (lambda (s) (symbol? (cdr s))) (gradient-stops v))))))))
(define shadows/c
  (flat-named-contract '(listof shadow-of-a-colour?)
                       (lambda (v) (and (list? v) (andmap (lambda (s) (and (shadow? s) (not (symbol? (shadow-color s))))) v)))))

(define (resolve-roles v role->colour)
  (define (colour c) (if (symbol? c) (parse-color (role->colour c)) c))
  (cond [(gradient? v) (with-stops v (for/list ([s (in-list (gradient-stops v))]) (cons (car s) (colour (cdr s)))))]
        [(shadow? v) (struct-copy shadow v [color (colour (shadow-color v))])]
        [else (for/list ([s (in-list v)]) (resolve-roles s role->colour))]))

;; A blur is drawn as three box blurs, which end 3/2 of it away from the edge (gfx.rkt); a pixel more is for rounding.
(define (shadow-reach shadows)
  (for/fold ([l 0] [t 0] [r 0] [b 0]) ([s (in-list shadows)])
    (define out (+ (* 3/2 (shadow-blur s)) (shadow-spread s) 1))
    (values (max l (- out (shadow-x s))) (max t (- out (shadow-y s))) (max r (+ out (shadow-x s))) (max b (+ out (shadow-y s))))))
