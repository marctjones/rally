#lang racket/base
;; What elements show round, under and over what they draw: shadows, opacity, filters, materials, and the way each goes to
;; another value (docs/DESIGN.md section 6, "Paints, shadows and opacity"). A frame settles them once styles and places are.
(require racket/list (only-in "../../drawing/color.rkt" color-with-alpha parse-color relative-luminance rgba-alpha) "../../base/geom.rkt"
         "../../tree/element.rkt" "../../drawing/theme.rkt" "../../drawing/paint.rkt" "../../drawing/on-the-way.rkt"
         (only-in "../../drawing/motion.rkt" prop:interpolate transition-for) "../../drawing/effect.rkt" "../../drawing/material.rkt"
         "../../drawing/current-backend.rkt" "../../drawing/drawing-backend.rkt" "state.rkt" "scene.rkt" "damage.rkt")
(provide style-moves? effect-goal settle-effects! drop-effects! slow-frames dark-theme?)

;; What el has now, from its arguments and its style; what the style's 'transition covers is on its way there, and the
;; next frame looks again.
(define (current-effect el)
  (define goal (effect-goal el))
  (define spec (hash-ref (element-style-map el) 'transition #f))
  (define now (and spec (element-shown? el) (element-frame-time el)))
  (define r (element-root-of el))
  (cond
    [now
     (define b (element-bounds el)) (define theme (element-theme el))
     (define target (hasheq 'transition spec 'shadow (effect-shadows goal) 'shadow-radius (effect-radius goal) 'opacity (effect-opacity goal)
                            'effects (effect-filters goal) 'place (place (rect-x b) (rect-y b)) 'arrive 1))
     (define kept (element-datum el 'effect #f))      ; its track, with the parent that its place is in
     (define was
       (cond
         [(not kept) (and (arrives? r el) (track-from theme (hash-set target 'arrive 0)))]
         ;; in a window that changes its size, and in another container, it is at its place
         [(or (root-resized? r) (not (eq? (car kept) (element-parent el)))) #f]
         [else (cdr kept)]))
     (define t (track-toward was theme target now))
     (hash-set! (element-data el) 'effect (cons (element-parent el) t))
     (define-values (shown names) (track-now t now))
     (unless (null? names) (element-animate! el '(effect)))
     (define (unit name) (max 0 (min 1 (hash-ref shown name))))
     (with-fades (hash-ref shown 'shadow) (max 0 (hash-ref shown 'shadow-radius)) (effect-overflow goal) (* (unit 'opacity) (unit 'arrive))
                 (hash-ref shown 'effects) (and (or (memq 'opacity names) (memq 'effects names) (memq 'arrive names)) #t)
                 (if (memq 'place names) (offset-from (hash-ref shown 'place) b (root-scale r)) no-offset)
                 (effect-under goal))]
    [else
     (when (element-datum el 'effect #f) (hash-remove! (element-data el) 'effect))
     (if (null? (effect-filters goal))
         goal
         (with-fades (effect-shadows goal) (effect-radius goal) (effect-overflow goal) (effect-opacity goal) (effect-filters goal) #f no-offset (effect-under goal)))]))
;; A fade is opacity by another name, and blurs and colours come out the same before it as after.
(define (with-fades shadows radius overflow opacity filters moving? offset under)
  (effect shadows radius overflow (* opacity (filters-opacity filters)) (filter-not fade-filter? filters) moving? offset under))
;; Where an element is in its parent, as a value a transition can cover.
(struct place (x y) #:transparent
  #:property prop:interpolate
  (lambda (a b t)
    (define (between of) (+ (of a) (* t (- (of b) (of a)))))
    (place (between place-x) (between place-y))))
;; in whole pixels of the display, so that text stays sharp on its way
(define (offset-from p b scale)
  (define (whole d) (/ (round (* d scale)) scale))
  (define x (whole (- (place-x p) (rect-x b)))) (define y (whole (- (place-y p) (rect-y b))))
  (if (and (zero? x) (zero? y)) no-offset (cons x y)))
(define (style-moves? el name) (and (transition-for (hash-ref (element-style-map el) 'transition #f) name) #t))
;; Whether el, which shows for the first time, comes to where others are already, and not with all that is around it.
(define (arrives? r el)
  (define p (element-parent el))
  (if p (and (element-painted p) #t) (not (eq? el (root-element r)))))

(define (effect-goal el)
  (define given (property el 'shadow)) (define opacity (property el 'opacity))
  (define overflow (call-hook el paint overflow element-type-overflow 0 #:check real?))
  (define filters
    (let* ([given (property el 'effects)] [v (and given (theme-value (element-theme el) given))])
      (if (and (pair? v) (andmap filter-value? v)) v '())))
  (define under (goal-under el))
  (cond
    [given
     (define t (element-theme el))
     (define v (theme-value t given))
     (define shadows (filter (lambda (s) (positive? (rgba-alpha (shadow-color s)))) (cond [(shadow? v) (list v)] [(list? v) v] [else '()])))
     (define radius (theme-value t (or (property el 'shadow-radius) (and (type-property (element-type el) 'radius) (property el 'radius)) 0)))
     (if (null? shadows) (effect '() 0 overflow opacity filters #f no-offset under) (effect shadows (if (real? radius) radius 0) overflow opacity filters #f no-offset under))]
    [(and (eqv? opacity 1) (zero? overflow) (null? filters) (not under)) no-effect]
    [else (effect '() 0 overflow opacity filters #f no-offset under)]))
;; What the material that is el's background puts under it. Whether that is glass is said by material.rkt's material-shown alone.
;; A type with a background of its own draws the fallback itself, and draws none over glass (paint-kit/base.rkt); for any
;; other the root draws it.
(define (goal-under el)
  (define type (element-type el))
  (define own? (type-property type 'background))
  (define given (if own? (property el 'background) (hash-ref (element-style-map el) 'background #f)))
  (define t (element-theme el))
  (define m (and given (theme-material t given)))
  (cond
    [m
     (define r (element-root-of el))
     (define radius
       (let ([v (theme-value t (if (type-property type 'radius) (property el 'radius) (hash-ref (element-style-map el) 'radius 0)))])
         (if (real? v) (max 0 v) 0)))
     (define features (drawing-backend-features (current-drawing-backend)))
     (define top (element-root el))
     (define surfaced? (and (memq top (root-surfaced r)) #t))
     (case (material-shown m #:plain? (or (theme-axis t 'reduced-transparency?) (memq (theme-axis t 'scheme) '(high-contrast high-contrast-light)))
                           ;; over the window's own content the system's would show what is behind it all, like a hole
                           #:system (if (and (root-backdrop-host r) (memq 'clear features) (or surfaced? (eq? top (root-element r))))
                                        (car (root-backdrop-host r))
                                        '())
                           ;; under what is in a popup of the host's there is nothing of the window's
                           #:blurs? (and (memq 'blur features) (not surfaced?))
                           #:slow? (>= (root-slow r) slow-frames))
       [(glass)
        (define-values (sigma saturation colour) (material-glass m))
        (glass radius sigma saturation (color-scaled (tint-filter-color colour) (tint-filter-amount colour)))]
       [(system) (behind radius (material-source m) (dark-theme? t))]
       [else
        (define paint (and (not own?) (theme-value t (material-fallback m))))
        (and paint (ground radius paint))])]
    [else #f]))
;; whether t is a dark theme: what the system lays is to be as dark, also when the system's own look is light
(define (dark-theme? t) (< (relative-luminance (theme-color t 'window)) 1/5))
(define (color-scaled c amount)
  (define ink (parse-color c))
  (color-with-alpha ink (* amount (rgba-alpha ink))))
(define (settle-effects! r)
  (define due (remove-duplicates (root-effects-due r) eq?))
  (set-root-effects-due! r '())
  (drop-effects! r)
  (for ([el (in-list due)] #:when (still-in r el)) (note-effect! r el)))

;; Brings the table up to date for el, and damages where that shows.
(define (note-effect! r el)
  (define was (effect-of r el)) (define now (current-effect el))
  (unless (equal? was now)
    (define (damage-cover!) (add-damage! r (effect-ink r el)) (damage-reshaped! r el))
    (damage-cover!)
    ;; what in it shows past it is about to be drawn elsewhere, so where it was is damaged while that can be told
    (unless (and (equal? (effect-offset was) (effect-offset now)) (equal? (effect-filters was) (effect-filters now))) (note-effects! r el))
    (if (equal? now no-effect) (hash-remove! (root-effects r) el) (hash-set! (root-effects r) el now))
    (set-root-reshaped! r (if (reshapes? now) (hash-set (root-reshaped r) el #t) (hash-remove (root-reshaped r) el)))
    ;; where all that is in it shows; assistive technology is told once it is there, and not of each step
    (unless (equal? (effect-filters was) (effect-filters now)) (mark-accessibility! r el 'subtree))
    (when (and (not (effect-moving? now)) (or (effect-moving? was) (reshapes? was) (reshapes? now))) (set-root-accessibility-dirty?! r #t))
    (unless (equal? (effect-under was) (effect-under now)) (note-under! r el (effect-under now)))
    (unless (effect-moving? now) (when (element-datum el 'layer #f) (hash-remove! (element-data el) 'layer)))
    (damage-cover!)
    ;; all in el is drawn at the new opacity, offset and through the new filters, also where el itself draws what it did
    (unless (and (equal? (effect-offset was) (effect-offset now)) (eqv? (effect-opacity was) (effect-opacity now)) (equal? (effect-filters was) (effect-filters now))) (note-damage! r el))))

;; Glass blurs what the frame holds under it, so a frame that paints any of it has to paint it all, and, since its blur reads
;; past its edge, all that lies within the blur's reach as well: what a frame holds there may have been drawn above the glass.
;; Glass in what filters are laid on, or in what is not opaque, finds under it only what is drawn in that.

;; el has other glass, or none any more, or another ground. Its painter asks for 'glass (paint-kit/base.rkt's element-look).
(define (note-under! r el under)
  (define glass-now? (or (glass? under) (behind? under)))
  (set-root-glazed! r (if glass-now? (hash-set (root-glazed r) el under) (hash-remove (root-glazed r) el)))
  (unless (eq? glass-now? (element-datum el 'glass #f))
    (if glass-now? (hash-set! (element-data el) 'glass #t) (hash-remove! (element-data el) 'glass))
    (invalidate! el '(paint)))
  (note-damage! r el))
;; ms: how long a frame with glass took to paint. After slow-frames of them in a row over budget the window has fallbacks.
(define slow-frames 3)
;; Lets go of what left the tree; it is noted anew if it comes back.
(define (drop-effects! r)
  (for ([el (in-list (hash-keys (root-effects r)))] #:unless (still-in r el))
    (hash-remove! (root-effects r) el)
    (set-root-reshaped! r (hash-remove (root-reshaped r) el))
    (set-root-glazed! r (hash-remove (root-glazed r) el))
    (hash-remove! (element-data el) 'glass)))
