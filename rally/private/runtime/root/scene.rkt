#lang racket/base
;; Where the elements of a root show, which their bounds alone do not say: a shadow, a focus ring or a filter shows outside
;; them, and what clips cuts them (docs/DESIGN.md section 6, "Paints, shadows and opacity"). All in the last frame's layout, and nothing here draws.
(require "../../base/geom.rkt" "../../tree/element.rkt" "../../mechanisms/layout.rkt" "../../drawing/paint.rkt" "../../drawing/effect.rkt" "state.rkt")
(provide (struct-out effect) (struct-out glass) (struct-out ground) (struct-out behind) no-offset no-effect offset? spills? reshapes? layered?
  effect-of (struct-out ghost) ghost-ink overflow-in shown-box content-box carried point-within moved-by element-shown-bounds element-sight element-watch-sight! look-at-sights! shown-from outline-of
  drawn drawn-ink effect-ink (struct-out past-clip) find-past-clips effect-covers (struct-out scene) scene-of)

;;
;; root-effects holds the few elements that throw a shadow or are not opaque, each with what it was last known to have:
;; an element outside it costs a frame nothing. A shadow shows outside its element's bounds, and so does what a type's
;; painter draws there (#:overflow), so it is damage of its own, when it changes and when the element, or one that holds it, moves, comes or goes.
;; Filters (effect.rkt) are laid on the element's picture, a layer. What they blur or move is damaged whole when anything in it is.
;; filters: resolved, without the fades, which are in opacity. moving?: opacity or filters are on their way, so its picture
;; is kept from frame to frame and drawn again only when what is in it is another (rally #303). offset: how far from its place it
;; is drawn while it moves there (rally #359); unlike a filter's shift, the pointer and assistive technology know nothing of it.
;; under: what a material (material.rkt) puts under all that the element draws, a glass, a ground or a
;; behind, or #f.
(struct effect (shadows radius overflow opacity filters moving? offset under) #:transparent)
(struct glass (radius sigma saturation tint) #:transparent)
(struct ground (radius paint) #:transparent)
(struct behind (radius name dark?) #:transparent)   ; the system's, behind the window, by name
(define no-offset '(0 . 0))
(define no-effect (effect '() 0 0 1 '() #f no-offset #f))
(define (offset? fx) (not (equal? (effect-offset fx) no-offset)))
;; Whether an element with this one shows elsewhere than in its bounds.
(define (spills? fx) (or (pair? (effect-shadows fx)) (positive? (effect-overflow fx)) (reshapes? fx)))
(define (reshapes? fx) (or (offset? fx) (filters-reshape? fx)))
(define (filters-reshape? fx) (for/or ([f (in-list (effect-filters fx))]) (not (or (tint-filter? f) (saturate-filter? f)))))
(define (layered? fx) (or (effect-moving? fx) (pair? (effect-filters fx))))
(define (effect-of r el) (hash-ref (root-effects r) el no-effect))
(struct ghost (parent spec box ops run))
;; where it shows, in the surface's coordinates
(define (ghost-ink r g)
  (define p (ghost-parent g)) (define b (element-bounds p))
  (define box (if (element-clips? p) (rect-intersect (ghost-box g) (element-clip-rect p)) (ghost-box g)))
  (carried r p (rect-translate box (rect-x b) (rect-y b)) #f))
(define (ghosts-by-parent r)
  (for/fold ([by (hasheq)]) ([g (in-list (root-ghosts r))]) (hash-update by (ghost-parent g) (lambda (gs) (append gs (list g))) '())))
(define (in-reshaped? r el)
  (and (not (hash-empty? (root-reshaped r)))
       (for/or ([a (in-list (element-ancestors el))]) (hash-ref (root-reshaped r) a #f))))
;; Where the filters of el, at its bounds b, and its way to its place take the box q
(define (reshaped-box fx b q)
  (define filters (effect-filters fx))
  (define m (filters-matrix filters b))
  (define blurred (grown q (filters-reach filters)))
  (define filtered (if m (matrix-box m blurred) blurred))
  (rect-translate filtered (car (effect-offset fx)) (cdr (effect-offset fx))))
;; The elements on screen that lie past the edge of the one they are in, where that is el or in el; el #f: all of them.
(define (overflow-in r el)
  (for*/list ([p+kids (in-list (overflowing-elements el))]
              [p (in-value (car p+kids))]
              #:when (and (still-in r p) (element-shown? p))
              [k (in-list (cdr p+kids))] #:when (and (eq? (element-parent k) p) (element-visible? k)))
    k))
;; All that el and what is in it show, in the coordinates of its parent.
(define (shown-box r el)
  (define box (content-box r el)) (define fx (effect-of r el))
  (if (reshapes? fx) (reshaped-box fx (element-bounds el) box) box))
;; All that el and what is in it draw, before el's own filters, in the coordinates of its parent.
(define (content-box r el)
  (define effects (root-effects r))
  (define (with-cover box e fx) (rect-with box (carried r e (if (reshapes? fx) (content-box r e) (effect-cover r e)) el)))
  (define own
    (for/fold ([box (rect-with (element-bounds el) (own-cover r el))]) ([k (in-list (overflow-in r el))])
      (rect-with box (carried r k (element-bounds k) el))))
  (for/fold ([box own]) ([e+fx (in-list (entries-within effects el))] #:when (and (not (eq? (car e+fx) el)) (spills? (cdr e+fx))))
    (with-cover box (car e+fx) (cdr e+fx))))
;; A box in the coordinates of e's parent, before e's filters, as it shows in those of top's parent, before top's: through the
;; filters on the way and cut by what clips there. top #f: all the way to the surface.
(define (carried r e q top)
  (cond
    [(eq? e top) q]
    [else
     (define fx (effect-of r e))
     (define shown (if (reshapes? fx) (reshaped-box fx (element-bounds e) q) q))
     (define p (element-parent e))
     (cond
       [(not p) shown]
       [else
        (define in-child (if (element-type-child-boundaries? (element-type p)) (rect-intersect shown (element-bounds e)) shown))
        (define in-parent (if (element-clips? p) (rect-intersect in-child (element-clip-rect p)) in-child))
        (carried r p (rect-translate in-parent (rect-x (element-bounds p)) (rect-y (element-bounds p))) top)])]))
;; A point of the surface as el has it: taken back through what moves el and what it is in, the outermost first.
(define (point-within r el x y)
  (if (hash-empty? (root-reshaped r))
      (values x y)
      (for/fold ([x x] [y y]) ([e (in-list (reverse (cons el (element-ancestors el))))])
        (define m (moved-by r e))
        (define back (and m (matrix-inverse m)))
        (if back (matrix-point back x y) (values x y)))))
;; the matrix that moves e, in the surface's coordinates, or #f
(define (moved-by r e)
  (and (hash-ref (root-reshaped r) e #f) (filters-matrix (effect-filters (effect-of r e)) (element-absolute-bounds e))))
;; What the ancestors that clip leave in sight of el, in its own coordinates, by the last layout: its bounds, or a part of them. All of it while it or what it
;; is in is drawn elsewhere than there, as on the way to its place.
(define (element-sight el)
  (define r (element-root-of el))
  (define b (element-bounds el))
  (define moved? (and r (for/or ([e (in-list (cons el (element-ancestors el)))]) (reshapes? (effect-of r e)))))
  (cond [(or (not r) moved?) (rect 0 0 (rect-w b) (rect-h b))]
        [else (define at (element-absolute-bounds el))
              (rect-translate (cut-by-ancestors el b) (- (rect-x at)) (- (rect-y at)))]))
;; proc, or #f for none, in each frame that el is shown in, after the layout and before the paint: for a painter that draws what is in sight, and has to
;; draw again when more of it is. The element's list of what it drew says nothing of that, since scrolling moves it as it is.
(define (element-watch-sight! el proc)
  (define r (element-root-of el))
  (when r (if proc (hash-set! (root-sights r) el proc) (hash-remove! (root-sights r) el))))
(define (look-at-sights! r)
  (unless (hash-empty? (root-sights r))
    (for ([(el proc) (in-hash (hash-copy (root-sights r)))])
      (cond [(not (still-in r el)) (hash-remove! (root-sights r) el) (hash-remove! (root-stale-hints r) el)]
            [(element-shown? el) (proc)]))))
;; Where el shows, in the surface's coordinates: its bounds, through every filter that moves it.
(define (element-shown-bounds el)
  (define r (element-root-of el))
  (define b (element-absolute-bounds el))
  (if r (shown-from r el b) b))
(define (shown-from r el b)
  (if (hash-empty? (root-reshaped r))
      b
      (for/fold ([b b]) ([e (in-list (cons el (element-ancestors el)))])
        (define m (moved-by r e))
        (if m (matrix-box m b) b))))

;; The box el's shadow follows, in el's coordinates; what its painter draws in, and that with its shadows, in the
;; coordinates of its parent.
(define (outline-of el)
  (define b (element-bounds el))
  (call-hook el paint outline element-type-outline (rect 0 0 (rect-w b) (rect-h b)) #:check rect? (rect-w b) (rect-h b)))
(define (drawn r el) (grown (element-bounds el) (effect-overflow (effect-of r el))))
(define (effect-cover r el) (if (spills? (effect-of r el)) (own-cover r el) nothing))
(define (own-cover r el)
  (define fx (effect-of r el)) (define shadows (effect-shadows fx))
  (define b (element-bounds el))
  (cond
    [(rect-empty? b) nothing]
    [(null? shadows) (drawn r el)]
    [else
     (define-values (left top right bottom) (shadow-reach shadows))
     (define o (outline-of el))
     (rect-with (drawn r el)
                (rect (+ (rect-x b) (rect-x o) (- left)) (+ (rect-y b) (rect-y o) (- top)) (+ (rect-w o) left right) (+ (rect-h o) top bottom)))]))
;; The same two in the surface's, cut by what clips el; what el's painter draws may show past that (drawn-reach).
;; An element that has no place yet draws nothing, and need not climb: each new one is styled before it is laid out.
(define (drawn-ink r el)
  (define own (drawn r el))
  (cond [(rect-empty? own) nothing]
        [else (define-values (ink clipper) (drawn-reach r el)) ink]))
(define (effect-ink r el)
  (define cover (effect-cover r el))
  (cond [(rect-empty? cover) cover]
        ;; the edge of a picture that is turned or scaled is smoothed, half a pixel past where it is
        [(reshapes? (effect-of r el)) (grown (carried r el (content-box r el) #f) 1)]
        [else (rect-with (cut-by-ancestors el cover) (drawn-ink r el))]))

;; What el's painter draws outside its bounds (#:overflow) also shows past an ancestor that clips, on each side where the
;; bounds end inside it: a control at the edge of a scroll area keeps its whole focus ring, and one that is scrolled
;; partly out of sight shows nothing past the edge it goes under (rally #319).
;; -> where el's painter shows, in the surface's coordinates, and the outermost ancestor that clips, or #f.
(define (drawn-reach r el)
  (let climb ([e el] [b (element-bounds el)] [ink (drawn r el)] [clipper #f])   ; b, ink: in the coordinates of e's parent
    (define p (element-parent e))
    (cond
      [(not p) (values ink clipper)]
      [else
       (define pb (element-bounds p))
       (define boundary (and (element-type-child-boundaries? (element-type p)) (element-bounds e)))
       (define view (and (element-clips? p) (element-clip-rect p)))
       (define clip (if (and boundary view) (rect-intersect boundary view) (or boundary view)))
       (define (up q) (rect-translate q (rect-x pb) (rect-y pb)))
       ;; what a type of a program's draws ends at the edge of the view that an owner has; Rally's own, as a focus ring, does not
       (define cut (if (and (element-edge? p) (element-type-outside? (element-type el))) (lambda (ink b clip) (rect-intersect ink clip)) cut-past))
       (climb p (up b) (up (if clip (cut ink b clip) ink)) (if clip p clipper))])))
;; ink cut by clip, but only on the sides where b goes past it.
(define (cut-past ink b clip)
  (cond
    [(rect-empty? (rect-intersect b clip)) (rect-intersect ink clip)]
    [else
     (define x0 (if (>= (rect-x b) (rect-x clip)) (rect-x ink) (max (rect-x ink) (rect-x clip))))
     (define y0 (if (>= (rect-y b) (rect-y clip)) (rect-y ink) (max (rect-y ink) (rect-y clip))))
     (define x1 (if (<= (rect-right b) (rect-right clip)) (rect-right ink) (min (rect-right ink) (rect-right clip))))
     (define y1 (if (<= (rect-bottom b) (rect-bottom clip)) (rect-bottom ink) (min (rect-bottom ink) (rect-bottom clip))))
     (rect x0 y0 (max 0 (- x1 x0)) (max 0 (- y1 y0)))]))
;; a without b, which is in it, as rectangles that do not overlap.
(define (rect-minus a b)
  (if (rect-empty? b)
      (list a)
      (filter (lambda (q) (not (rect-empty? q)))
              (list (rect (rect-x a) (rect-y a) (rect-w a) (- (rect-y b) (rect-y a)))
                    (rect (rect-x a) (rect-bottom b) (rect-w a) (- (rect-bottom a) (rect-bottom b)))
                    (rect (rect-x a) (rect-y b) (- (rect-x b) (rect-x a)) (rect-h b))
                    (rect (rect-right b) (rect-y b) (- (rect-right a) (rect-right b)) (rect-h b))))))

;; What element shows past the edge of clipper, the outermost ancestor that clips: rects, in the surface's coordinates.
;; The clipper draws it, once what is in it is painted. What filters are laid on shows nothing past it.
(struct past-clip (element clipper rects) #:transparent)
(define (find-past-clips r)
  (for*/list ([(el fx) (in-hash (root-effects r))] #:when (and (positive? (effect-overflow fx)) (element-shown? el)
                                                               (not (for/or ([e (in-list (cons el (element-ancestors el)))]) (define fx (effect-of r e)) (or (offset? fx) (pair? (effect-filters fx)))))))
    (define-values (ink clipper) (drawn-reach r el))
    (past-clip el clipper (if (or (not clipper) (rect-empty? ink)) '() (rect-minus ink (cut-by-ancestors el (drawn r el)))))))

;; For a paint: each element whose subtree shows outside its bounds, by an effect or since it did not fit -> what that covers in the surface, up to the first
;; ancestor that clips, or to the top for what shows past those. A paint goes into an element when the damage meets its
;; bounds or this.
(define (effect-covers r past)
  (define (cover-up covers e rects)
    (if e
        (cover-up (hash-update covers e (lambda (c) (foldl rect-with c rects)) nothing) (element-parent e) rects)
        covers))
  (define (with-ink covers el ink)
    (if (rect-empty? ink)
        covers
        (let climb ([e el] [covers covers])
          (define with (hash-update covers e (lambda (c) (rect-with c ink)) nothing))
          (define p (element-parent e))
          (if (and p (not (element-clips? p)) (not (element-type-child-boundaries? (element-type p)))) (climb p with) with))))
  (define past-covers
    (for/fold ([covers (hasheq)]) ([p (in-list past)] #:when (pair? (past-clip-rects p))) (cover-up covers (past-clip-clipper p) (past-clip-rects p))))
  ;; the picture of one that is blurred or moved is painted whole, so only where it shows itself counts
  (define with-effects
    (for/fold ([covers past-covers]) ([(el fx) (in-hash (root-effects r))] #:when (and (spills? fx) (not (in-reshaped? r el))))
      (with-ink covers el (effect-ink r el))))
  (define with-overflow
    (for/fold ([covers with-effects]) ([k (in-list (overflow-in r #f))] #:unless (or (hash-ref (root-reshaped r) k #f) (in-reshaped? r k)))
      (with-ink covers k (element-damage-bounds k))))
  (for/fold ([covers with-overflow]) ([g (in-list (root-ghosts r))] #:unless (in-reshaped? r (ghost-parent g)))
    (with-ink covers (ghost-parent g) (ghost-ink r g))))
;; What a paint goes by, the same for every element of it. effects, covers, past: root-effects, effect-covers and
;; find-past-clips; ghosts: ghosts-by-parent.
(struct scene (effects covers past ghosts))
(define (scene-of r)
  (define past (find-past-clips r))
  (scene (root-effects r) (effect-covers r past) past (ghosts-by-parent r)))
