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
;;   paint/c   shadows/c              what a surface draws: colours only, no roles
;;   (resolve-roles v role->colour)   a gradient, a shadow or a list of shadows with its roles as colours
;;   (shadow-reach shadows)           -> how far they show left of, above, right of and below the shape
;;   (interpolate a b t)              the value t of the way from a to b, for a transition: two colours, numbers, paints
;;                                    or lists of shadows, or either of them and #f, which is none
(require racket/class racket/draw racket/list racket/math racket/contract/base "color.rkt")
(define side/c (or/c 'top 'bottom 'left 'right 'top-left 'top-right 'bottom-left 'bottom-right))
(define unit/c (real-in 0 1))
(define ink/c (or/c symbol? color/c))
(define stops/c (and/c (listof (cons/c unit/c ink/c)) pair?
                       (flat-named-contract 'rising-places (lambda (ss) (apply <= 0 (map car ss))))))
(define dim/c (and/c rational? (not/c negative?)))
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
  [paint/c flat-contract?]
  [shadows/c flat-contract?]
  [resolve-roles (-> (or/c gradient? shadow? (listof shadow?)) (-> symbol? color/c) (or/c gradient? shadow? (listof shadow?)))]
  [shadow-reach (-> (listof shadow?) (values dim/c dim/c dim/c dim/c))]
  [interpolate (-> any/c any/c unit/c any/c)]))

;; A colour that is not a role is a color% from the start, so two values that say the same are equal.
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

;; ---- between two values -----------------------------------------------------------------------------

(define (interpolate a b t)
  (cond
    [(or (equal? a b) (= t 0)) a]
    [(= t 1) b]
    [(and (real? a) (real? b)) (mix a b t)]
    [(and (shadow? a) (shadow? b)) (car (mix-shadows (list a) (list b) t))]
    [(or (shadow-like? a) (shadow-like? b))
     (if (and (or (not a) (shadow-like? a)) (or (not b) (shadow-like? b)))
         (mix-shadows (as-shadows a) (as-shadows b) t)
         (nearer a b t))]
    [else
     (define p (as-paint a)) (define q (as-paint b))
     ;; none, beside a paint, is that paint at no strength
     (define p* (if (and (not a) q) (faded q) p)) (define q* (if (and (not b) p) (faded p) q))
     (or (and p* q* (mix-paints p* q* t)) (nearer a b t))]))
;; two values with nothing between them change over in the middle
(define (nearer a b t) (if (< t 1/2) a b))
(define (mix a b t) (+ a (* (- b a) t)))

(define (as-paint v)
  (cond [(or (gradient? v) (is-a? v color%)) v]
        [(and (string? v) (or (regexp-match? #rx"^#" v) (send the-color-database find-color v))) (parse-color v)]
        [else #f]))
(define (role? c) (symbol? c))
(define (faded p)
  (if (gradient? p)
      (with-stops p (for/list ([s (in-list (gradient-stops p))]) (cons (car s) (clear (cdr s)))))
      (clear p)))
(define (clear c)
  (if (role? c) c (make-object color% (send c red) (send c green) (send c blue) 0.0)))

;; Two colours, each weighed by its alpha, so one that fades in does not pass through the hue of the clear one.
(define (mix-colours a b t)
  (cond
    [(or (role? a) (role? b)) (nearer a b t)]
    [else
     (define aa (send a alpha)) (define ba (send b alpha)) (define alpha (mix aa ba t))
     (define (channel x y) (if (zero? alpha) 0 (min 255 (max 0 (exact-round (/ (mix (* aa x) (* ba y) t) alpha))))))
     (make-object color% (channel (send a red) (send b red)) (channel (send a green) (send b green))
                  (channel (send a blue) (send b blue)) (exact->inexact alpha))]))

(define (mix-paints a b t)
  (cond
    [(and (gradient? a) (gradient? b)) (and (same-course? a b) (mix-gradients a b t))]
    [(gradient? a) (mix-gradients a (evenly a b) t)]
    [(gradient? b) (mix-gradients (evenly b a) b t)]
    [else (mix-colours a b t)]))
;; colour c as a gradient that runs as g does
(define (evenly g c) (with-stops g (for/list ([s (in-list (gradient-stops g))]) (cons (car s) c))))
;; Whether two gradients run alike, so that one can turn into the other stop by stop.
(define (same-course? a b)
  (cond [(and (linear-gradient? a) (linear-gradient? b))
         (and (eq? (linear-gradient-from a) (linear-gradient-from b))
              (eq? (not (linear-gradient-length a)) (not (linear-gradient-length b))))]
        [else (and (radial-gradient? a) (radial-gradient? b))]))
(define (mix-gradients a b t)
  (define as (gradient-stops a)) (define bs (gradient-stops b))
  (define stops
    (cond
      [(= (length as) (length bs))
       (for/list ([s (in-list as)] [r (in-list bs)]) (cons (mix (car s) (car r) t) (mix-colours (cdr s) (cdr r) t)))]
      [else
       (for/list ([p (in-list (sort (remove-duplicates (append (map car as) (map car bs)) =) <))])
         (cons p (mix-colours (colour-at as p) (colour-at bs p) t)))]))
  (cond [(linear-gradient? a)
         (define n (linear-gradient-length a))
         (linear-gradient stops (linear-gradient-from a) (and n (mix n (linear-gradient-length b) t)))]
        [else
         (define c (radial-gradient-center a)) (define d (radial-gradient-center b))
         (radial-gradient stops (cons (mix (car c) (car d) t) (mix (cdr c) (cdr d) t))
                          (mix (radial-gradient-radius a) (radial-gradient-radius b) t))]))
(define (colour-at stops p)
  (let loop ([before (car stops)] [rest stops])
    (cond [(null? rest) (cdr before)]
          [(< (caar rest) p) (loop (car rest) (cdr rest))]
          [(= (caar rest) (car before)) (cdar rest)]
          [(< p (car before)) (cdr before)]
          [else (mix-colours (cdr before) (cdar rest) (/ (- p (car before)) (- (caar rest) (car before))))])))

(define (shadow-like? v) (or (shadow? v) (and (list? v) (andmap shadow? v))))
(define (as-shadows v) (cond [(not v) '()] [(shadow? v) (list v)] [else v]))
;; Pair by pair; one with no partner fades where it is.
(define (mix-shadows as bs t)
  (define (gone s) (struct-copy shadow s [color (clear (shadow-color s))]))
  (define (padded xs others) (append xs (map gone (drop others (min (length xs) (length others))))))
  (for/list ([a (in-list (padded as bs))] [b (in-list (padded bs as))])
    (shadow (mix (shadow-x a) (shadow-x b) t) (mix (shadow-y a) (shadow-y b) t) (mix (shadow-blur a) (shadow-blur b) t)
            (mix (shadow-spread a) (shadow-spread b) t) (mix-colours (shadow-color a) (shadow-color b) t))))
