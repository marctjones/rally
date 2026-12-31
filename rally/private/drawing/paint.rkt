#lang racket/base
;; Paints and shadows (layer 0; docs/DESIGN.md §6 "Paints, shadows and opacity"): what a shape is filled or outlined with
;; beyond one colour, and what it throws on what is behind it, as immutable values. Nothing here draws: gfx.rkt does.
;;
;;   (linear-gradient stops #:from 'top #:length #f)   from an edge or a corner of the shape it fills, to the other side,
;;                                    or over `length` pixels, whatever the shape's size: a line darker near its bottom
;;   (radial-gradient stops #:center (cons 1/2 1/2) #:radius 1/2)   in fractions of the shape; the radius is one of its
;;                                    longer side
;;   (sweep-gradient stops #:center (cons 1/2 1/2) #:rotate 0)   round a point, with the clock, from straight up or so many degrees past it
;;       #:mix, of all three: 'rgb, or 'oklab, where what is between two colours is what looks halfway (oklab.rkt)
;;       a linear one can go from any point to any other instead, #:from and #:to; a radial one can be an oval, by a pair of radii, turned
;;       by #:rotate degrees, whose colours start at a #:focus. #:units: whether points and radii are fractions of the shape ('shape) or
;;       places of the surface it is drawn on ('surface). #:spread: past the last stop, its colour ('pad), or the stops again ('repeat),
;;       or there and back ('reflect)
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
(define point/c (cons/c rational? rational?))
(define units/c (or/c 'shape 'surface))
(define spread/c (or/c 'pad 'repeat 'reflect))
(define mix/c (or/c 'rgb 'oklab))
;; how the colours of a group can meet those under it (gfx.rkt's call-with-blend), by the numbers the Skia library has for them
(define blend-modes '(multiply screen overlay darken lighten color-dodge color-burn hard-light soft-light difference exclusion hue saturation color luminosity))
(define size/c (and/c rational? (>/c 0)))
(define radius/c (or/c size/c (cons/c size/c size/c)))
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
  [rename make-linear linear-gradient (->* (stops/c) (#:from (or/c side/c point/c) #:to (or/c #f point/c) #:length (or/c #f (>/c 0)) #:units units/c #:spread spread/c #:mix mix/c) linear-gradient?)]
  [linear-gradient? (-> any/c boolean?)]
  [linear-gradient-from (-> linear-gradient? (or/c side/c point/c))]
  [linear-gradient-to (-> linear-gradient? (or/c #f point/c))]
  [linear-gradient-length (-> linear-gradient? (or/c #f (>/c 0)))]
  [rename make-radial radial-gradient (->* (stops/c) (#:center point/c #:radius radius/c #:focus (or/c #f point/c) #:rotate rational? #:units units/c #:spread spread/c #:mix mix/c) radial-gradient?)]
  [radial-gradient? (-> any/c boolean?)]
  [radial-gradient-center (-> radial-gradient? point/c)]
  [radial-gradient-radius (-> radial-gradient? radius/c)]
  [radial-gradient-focus (-> radial-gradient? (or/c #f point/c))]
  [radial-gradient-rotation (-> radial-gradient? rational?)]
  [rename make-sweep sweep-gradient (->* (stops/c) (#:center point/c #:rotate rational? #:units units/c #:mix mix/c) sweep-gradient?)]
  [sweep-gradient? (-> any/c boolean?)]
  [sweep-gradient-center (-> sweep-gradient? point/c)]
  [sweep-gradient-rotation (-> sweep-gradient? rational?)]
  [gradient-mix (-> gradient? mix/c)]
  [blend-modes (listof symbol?)]
  [gradient? (-> any/c boolean?)]
  [gradient-stops (-> gradient? stops/c)]
  [gradient-units (-> gradient? units/c)]
  [gradient-spread (-> gradient? spread/c)]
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

(struct gradient (stops units spread mix) #:transparent)
;; from: a side, and then length may say how far, or a point, and then to is the other
(struct linear-gradient gradient (from to length) #:transparent)
;; radius: one, or a pair, across and down before it is turned. focus: #f for the center
(struct radial-gradient gradient (center radius focus rotation) #:transparent)
(struct sweep-gradient gradient (center rotation) #:transparent)
(define (settle-stops stops) (for/list ([s (in-list stops)]) (cons (car s) (settled (cdr s)))))
(define (make-linear stops #:from [from 'top] #:to [to #f] #:length [length #f] #:units [units 'shape] #:spread [spread 'pad] #:mix [mix 'rgb])
  (define (refuse message) (raise-arguments-error 'linear-gradient message "from" from "to" to "length" length "units" units))
  (cond [(symbol? from) (when (or to (eq? units 'surface)) (refuse "a gradient from a side goes over its shape: #:to and #:units are for one from a point"))]
        [(not to) (refuse "a gradient from a point needs a #:to")]
        [length (refuse "a gradient from a point ends at #:to: #:length is for one from a side")])
  (linear-gradient (settle-stops stops) units spread mix from to length))
(define (make-radial stops #:center [center (cons 1/2 1/2)] #:radius [radius 1/2] #:focus [focus #f] #:rotate [degrees 0] #:units [units 'shape] #:spread [spread 'pad] #:mix [mix 'rgb])
  (radial-gradient (settle-stops stops) units spread mix center radius focus degrees))
(define (make-sweep stops #:center [center (cons 1/2 1/2)] #:rotate [degrees 0] #:units [units 'shape] #:mix [mix 'rgb])
  (sweep-gradient (settle-stops stops) units 'pad mix center degrees))
;; g with other stops
(define (with-stops g stops)
  (cond [(linear-gradient? g) (struct-copy linear-gradient g [stops #:parent gradient stops])]
        [(radial-gradient? g) (struct-copy radial-gradient g [stops #:parent gradient stops])]
        [else (struct-copy sweep-gradient g [stops #:parent gradient stops])]))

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
