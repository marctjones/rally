#lang racket/base
;; Draws a root's elements on a frame, each from the list that its painter left, or by its painter.
(require "../../base/geom.rkt" "../../tree/element.rkt" "../../tree/action.rkt" "../../mechanisms/layout.rkt" "../../drawing/theme.rkt"
         "../../drawing/on-the-way.rkt"
         (only-in "../../drawing/gfx.rkt" call-with-clip call-with-translation call-with-opacity draw-shadow! fill-rect! fill-rounded-rect!)
         (submod "../../drawing/gfx.rkt" recording) "../../drawing/effect.rkt" "../../drawing/display-difference.rkt" "../../drawing/covered-ground.rkt"
         "../../drawing/drawing-backend.rkt" "state.rkt" "scene.rkt" "glass.rkt" "parts.rkt")
(provide start-work! count-work! end-work! root-paint! root-paint-popup! record-element keep-painted! keep-lists! current-replay-check paint-element root-paint-element!)

;; x, y: where the parent is
(define (paint-ghosts! r g ghosts x y)
  (for ([h (in-list ghosts)])
    (define box (ghost-box h))
    (define opacity (max 0 (min 1 (run-now (ghost-run h) (root-time r)))))
    (unless (or (zero? opacity) (rect-empty? box))
      (call-with-opacity g opacity (+ x (rect-x box)) (+ y (rect-y box)) (rect-w box) (rect-h box)
                         (lambda () (draw-list! g (ghost-ops h) x y))))))
(define (paint-past-clip! p g clip effects)
  (define el (past-clip-element p))
  (define at (element-absolute-bounds el))
  ;; the clipper's own opacity is in force already
  (define opacity
    (let up ([e el] [o 1]) (if (eq? e (past-clip-clipper p)) o (up (element-parent e) (* o (effect-opacity (hash-ref effects e no-effect)))))))
  (define rects (filter (lambda (q) (not (rect-empty? (rect-intersect clip q)))) (past-clip-rects p)))
  (unless (or (null? rects) (zero? opacity))
    (define (paint!)
      (define what (record-element el g))
      (for ([q (in-list rects)])
        (define (draw!)
          (call-with-translation g (rect-x at) (rect-y at)
            (lambda ()
              (draw-list! g (painted-under what) 0 0)
              (draw-list! g (painted-over what) 0 0))))
        (define seen (rect-intersect clip q))
        (call-with-clip g (rect-x seen) (rect-y seen) (rect-w seen) (rect-h seen)
          ;; the group is all of q, not what is damaged of it (#397, as in paint-element)
          (lambda () (if (= opacity 1) (draw!) (call-with-opacity g opacity (rect-x q) (rect-y q) (rect-w q) (rect-h q) draw!))))))
    (call-with-theme (element-theme el) paint!)))

(define (paint-watcher! r g)
  (define w (root-watcher r))
  (when w (perform #:owner #f (window-watcher-paint w) g)))
(define (start-work! r)
  (when (root-watcher r) (set-root-work! r (list (current-inexact-milliseconds) 0 0 '()))))
;; Runs thunk, which is r's work alone, and adds what was laid out and painted in it to the frame's: a frame is laid out in one turn and drawn in
;; a later one, and in between another window may have a frame of its own (rally #490).
(define (count-work! r thunk)
  (define-values (laid painted) (values (layouts-run) records))
  (begin0 (thunk)
          (let ([w (root-work r)])
            (when w (set-root-work! r (list (car w) (+ (cadr w) (- (layouts-run) laid)) (+ (caddr w) (- records painted)) (cadddr w)))))))
(define (end-work! r)
  (define w (root-watcher r))
  (define began (root-work r))
  (set-root-work! r #f)
  (when (and w began)
    (perform #:owner #f (window-watcher-on-frame w)
             (frame-work (- (current-inexact-milliseconds) (car began)) (cadr began) (caddr began) (cadddr began)))))

;; Lays what draw! draws, on a surface that measures as frame does, on frame, in one call to its backend, once `clear` is
;; made transparent. -> whether it could, as the backend's paint says.
(define (paint-on! frame draw! [clear '()])
  (define scale (frame-scale frame))
  (define g (make-gfx (/ (frame-wide frame) scale) (/ (frame-high frame) scale) scale))
  (draw! g)
  ((drawing-backend-paint (frame-backend frame)) frame (recorded g) clear))

;; Paints the tree on a frame, inside each damage rectangle (all of it when rects is #f), over the
;; theme's window colour. -> #f when what the frame was on is lost: all of it is to be painted on another. The ground of a rectangle is laid as it is painted and not before: two may
;; overlap, and what shows partly, as a round corner does, may not be drawn twice on one ground (rally #191).
(define (root-paint! r frame [rects #f])
  (in-frame r (lambda ()
    (define began (current-inexact-milliseconds))
    (define painted? (count-work! r (lambda () (paint-on! frame (lambda (g) (paint-root! r g rects))))))
    (when (for/or ([under (in-hash-values (root-glazed r))]) (glass? under)) (time-glass! r (- (current-inexact-milliseconds) began)))
    (end-work! r)
    painted?)))
(define (paint-root! r g rects)
  (define ground (theme-color (element-theme (root-element r)) 'window))
  (set-root-surface! r g)   ; what damage-differences! measures as
  (define all (rect 0 0 (root-width r) (root-height r)))
  (define s (scene-of r))
  (define (paint! el g clip) (paint-element el g clip 0 0 #f s))
  (for ([clip (in-list (or rects (list all)))])
    (call-with-clip g (rect-x clip) (rect-y clip) (rect-w clip) (rect-h clip)
                    (lambda ()
                      (define own (recording-gfx g))
                      (paint! (root-element r) own clip)
                      (define ops (recorded own))
                      (for ([q (in-list (ground-to-fill ops clip))]) (fill-rect! g ground (rect-x q) (rect-y q) (rect-w q) (rect-h q)))
                      (draw-list! g ops 0 0)
                      (for ([o (in-list (reverse (root-overlays r)))] #:unless (memq (overlay-element o) (root-surfaced r)))
                        (paint! (overlay-element o) g clip))
                      (paint-watcher! r g))))
  (define check (current-replay-check))
  (when check
    (check-replays (root-element r) g check)
    (for ([o (in-list (root-overlays r))]) (check-replays (overlay-element o) g check))))

;; Paints an overlay that has a popup of the host's on a frame, whose top left corner is that of the overlay's margins, inside
;; each of rects, which are in surface coordinates, as root-popup-damage gives them. The ground is clear, for its shadow and
;; its round corners.
(define (root-paint-popup! r el frame rects)
  (define b (popup-box el))
  (define s (scene-of r))
  ;; what is clear is so before any of it is painted, so no part may be painted twice
  (define apart
    (if (for*/or ([c (in-list rects)] [d (in-list rects)]) (and (not (eq? c d)) (not (rect-empty? (rect-intersect c d)))))
        (list (for/fold ([all (car rects)]) ([c (in-list (cdr rects))]) (rect-union all c)))
        rects))
  (define (paint! g)
    (call-with-translation g (- (rect-x b)) (- (rect-y b))
      (lambda ()
        (for ([c (in-list apart)])
          (call-with-clip g (rect-x c) (rect-y c) (rect-w c) (rect-h c) (lambda () (paint-element el g c 0 0 #f s) (paint-watcher! r g)))))))
  (in-frame r (lambda () (count-work! r (lambda () (paint-on! frame paint! (for/list ([c (in-list apart)]) (rect-translate c (- (rect-x b)) (- (rect-y b))))))))))

;; Under `current-replay-check`: after a paint, every element on screen whose list is kept, in the damage
;; or not, is compared with what its painter draws now. One still marked for paint is left out: damage
;; is on its way for it. One whose layout ran is not: nothing was damaged for it.
(define (check-replays el g check)
  (when (element-visible? el)
    (define was (element-painted el))
    (when (and was (not (flag? el 'paint)))
      (call-with-theme (element-theme el) (lambda () (check el (painted-ops was) (painted-ops (record-element el g))))))
    (for ([c (in-list (element-children el))]) (check-replays c g check))))

;; What el's painters draw now, with no stamp yet, measured as g measures; the drawing theme is the caller's to set.
(define records 0)   ; how many times an element's painters have run
(define (record-element el g)
  (set! records (add1 records))
  (define b (element-bounds el))
  (define-values (w h) (values (rect-w b) (rect-h b)))
  (define backdrop (property el 'backdrop))
  (define under (recording-gfx g))
  (define over (and (element-type-paint-over (element-type el)) (recording-gfx g)))
  (define whole?
    (and (not (hook-failed? (if backdrop (perform #:default hook-failed #:element el #:kind 'paint #:name 'backdrop backdrop el under w h) (void))))
         (not (hook-failed? (call-hook el paint paint element-type-paint hook-failed under w h)))
         (not (and over (hook-failed? (call-hook el paint paint-over element-type-paint-over hook-failed over w h))))))
  ;; one that failed is drawn as it was last
  (cond [whole? (painted #f (recorded under) (if over (recorded over) '()))]
        [(element-painted el) => (lambda (was) (struct-copy painted was [stamp #f]))]
        [else (painted #f '() '())]))

;; Display lists (design §6 "Drawing", rally #134; internal): an element's painter runs into a recording
;; surface, and what it drew is kept on the element and replayed for as long as the element is clean,
;; so damage that passes over an element that did not change runs none of its code. A painter runs
;; again when its element was marked for paint (a property, a state or a style changed, or its layout
;; ran), or when an ancestor's painter ran after its own did: an element may draw by what is above it
;; (a label with its button's look). Each run takes the next stamp of `paint-clock`, kept with the list.
;; What a type draws above its children (#:paint-over) is a list of its own, made by the same run.
(define paint-clock 0)
(define (keep-painted! el drawn)
  (set! paint-clock (add1 paint-clock))
  (set-element-painted! el (struct-copy painted drawn [stamp paint-clock]))
  (clear-flag! el 'paint) (clear-flag! el 'repaint))
;; el went into another container with all in it (move-child!): the lists that it and they drew are as new as any painter's
;; run, so those that ran above its new place since are no reason to run its own. One that draws by what it is in is marked.
(define (keep-lists! el)
  (let keep! ([e el])
    (define was (element-painted e))
    (when (and was (painted-stamp was)) (set-element-painted! e (struct-copy painted was [stamp paint-clock])))
    (for-each keep! (element-children e))))

;; For tests (runtime/display-list.rkt): #f, or a procedure given an element that is being replayed, the
;; list kept for it and what its painter draws now. The two differ when something the painter reads
;; changed and nothing marked the element for paint.
(define current-replay-check (make-parameter #f))

;; under: the theme the element's parent was painted with (#f at the top): the drawing theme is set
;; where a subtree's theme differs, and holds for the subtree. above: the newest stamp among the
;; ancestors' painters; #f: no painter runs, and each element is drawn as it was last. s: a scene.
(define (paint-element el g clip ox oy under s [above 0])
  ;; on a page (rally #766)
  (if (and (gfx-marking g) (element-visible? el))
      (draw-as-part! g el (lambda () (paint-element-itself el g clip ox oy under s above)))
      (paint-element-itself el g clip ox oy under s above)))
(define (paint-element-itself el g clip ox oy under s above)
  (when (element-visible? el)
    (define b (element-bounds el))
    (define fx (hash-ref (scene-effects s) el no-effect))
    (define x (+ ox (rect-x b) (car (effect-offset fx)))) (define y (+ oy (rect-y b) (cdr (effect-offset fx))))
    (define cover (hash-ref (scene-covers s) el #f))
    (define opacity (effect-opacity fx))
    (define here (rect-intersect clip (rect x y (rect-w b) (rect-h b))))
    (define shown (if cover (rect-with here (rect-intersect clip cover)) here))
    (unless (or (rect-empty? shown) (eqv? opacity 0))
      (define t (element-theme el))
      (define (paint! g clip)
        (define was (element-painted el))
        (define (record) (record-element el g))
        (define drawn
          (cond
            [(not above) (or was (painted #f '() '()))]
            [(and was (not (flag? el 'paint)) (>= (painted-stamp was) above))
             (cond
               [(flag? el 'repaint)
                ;; its layout ran and nothing of its own changed: what it draws may differ, what the
                ;; elements inside it read from it does not, so it keeps its stamp and they replay
                (define drawn (struct-copy painted (record) [stamp (painted-stamp was)]))
                (set-element-painted! el drawn)
                (clear-flag! el 'repaint)
                drawn]
               [else was])]
            [else
             (define drawn (record))
             (keep-painted! el drawn)
             drawn]))
        (unless (null? (effect-shadows fx))
          (define o (outline-of el))
          (draw-shadow! g (effect-shadows fx) (+ x (rect-x o)) (+ y (rect-y o)) (rect-w o) (rect-h o) (effect-radius fx)))
        (define under (effect-under fx))
        (when under
          (define o (outline-of el))
          (define-values (left top) (values (+ x (rect-x o)) (+ y (rect-y o))))
          (cond
            [(glass? under) (draw-glass! g left top (rect-w o) (rect-h o) (glass-radius under) (glass-sigma under) (glass-saturation under) (glass-tint under))]
            [(behind? under) (draw-clear! g left top (rect-w o) (rect-h o))]
            [(zero? (ground-radius under)) (fill-rect! g (ground-paint under) left top (rect-w o) (rect-h o))]
            [else (fill-rounded-rect! g (ground-paint under) left top (rect-w o) (rect-h o) (ground-radius under))]))
        ;; damage is reckoned from bounds, so what an element that shows part of its content draws ends at its own (rally #199), or as far out as it says
        (define (draw! ops) (if (gfx-marking g) (draw-words! g el ops (lambda () (draw-own! ops))) (draw-own! ops)))
        (define (draw-own! ops)
          (cond
            [(null? ops) (void)]
            [(element-type-repaint-boundary? (element-type el))
             (define own (rect-intersect clip (grown (rect x y (rect-w b) (rect-h b)) (effect-overflow fx))))
             (call-with-clip g (rect-x own) (rect-y own) (rect-w own) (rect-h own) (lambda () (draw-list! g ops x y)))]
            [else (draw-list! g ops x y)]))
        (draw! (painted-under drawn))
        (define below (and above (max above (painted-stamp (element-painted el)))))
        (define kids (element-children el))
        (define ghosts (hash-ref (scene-ghosts s) el '()))
        (unless (null? ghosts)
          (define (ghosts!) (paint-ghosts! (element-root-of el) g ghosts x y))
          (define view (and (element-clips? el) (rect-translate (element-clip-rect el) x y)))
          (if view (call-with-clip g (rect-x view) (rect-y view) (rect-w view) (rect-h view) ghosts!) (ghosts!)))
        (cond
          [(null? kids) (void)]
          [(element-type-child-boundaries? (element-type el))
           ;; each child is cut to its own bounds
           (for ([c (in-list kids)])
             (define cb (element-bounds c))
             (define inner (rect-intersect clip (rect (+ x (rect-x cb)) (+ y (rect-y cb)) (rect-w cb) (rect-h cb))))
             (unless (rect-empty? inner)
               (call-with-clip g (rect-x inner) (rect-y inner) (rect-w inner) (rect-h inner)
                               (lambda () (paint-element c g inner x y t s below)))))]
          [(element-clips? el)
           (define inner (rect-intersect clip (rect-translate (element-clip-rect el) x y)))
           (call-with-clip g (rect-x inner) (rect-y inner) (rect-w inner) (rect-h inner)
                           (lambda () (for ([c (in-list kids)]) (paint-element c g inner x y t s below))))]
          [else (for ([c (in-list kids)]) (paint-element c g clip x y t s below))])
        (draw! (painted-over drawn))
        (for ([p (in-list (scene-past s))] #:when (eq? (past-clip-clipper p) el)) (paint-past-clip! p g clip (scene-effects s))))
      (define (themed! g clip) (if (eq? t under) (paint! g clip) (call-with-theme t (lambda () (paint! g clip)))))
      (define (whole-box) (rect-translate (content-box (element-root-of el) el) (- x (rect-x b)) (- y (rect-y b))))
      (cond
        [(layered? fx)
         ;; all of it is drawn, whatever the damage: a blur and a matrix bring in what lies elsewhere, and what is kept is whole
         (define box (whole-box))
         (define inner (recording-gfx g))
         (themed! inner box)
         (define ops (recorded inner))
         (define keeper (and (effect-moving? fx) (keeper-for el ops box)))
         (define filters (effect-filters fx))
         (draw-layer! g keeper (if keeper (layer-keeper-version keeper) 0)
                      (if (= opacity 1) (picture-filters filters) (append (picture-filters filters) (list (fade-filter opacity))))
                      (filters-matrix filters (rect x y (rect-w b) (rect-h b)))
                      (rect-x box) (rect-y box) (rect-w box) (rect-h box) ops)]
        ;; on its way to its place: all of it is drawn there, since the damage and the covers of what is in it are not reckoned one by one
        [(and (offset? fx) (= opacity 1)) (themed! g (whole-box))]
        [(= opacity 1) (themed! g clip)]
        [else
         ;; the group's picture is as large whatever the damage: Skia reckons a smoothed edge from where the bounds of what it draws
         ;; on cut the shape, so in a smaller one the edges differ from those round the damage (#397)
         (define all (rect-with (rect x y (rect-w b) (rect-h b)) (or cover nothing)))
         (call-with-opacity g opacity (rect-x all) (rect-y all) (rect-w all) (rect-h all) (lambda () (themed! g (if (offset? fx) (whole-box) clip))))]))))
;; What stands for el's picture while its opacity or its filters are on their way (gfx.rkt's draw-layer!), with a version for
;; what is in it now. It goes when they are there (note-effect!), and the backend's picture with it.
(define (keeper-for el ops box)
  (define k (hash-ref! (element-data el) 'layer (lambda () (layer-keeper 0 ops box))))
  (unless (and (equal? box (layer-keeper-box k)) (same-drawing? ops (layer-keeper-ops k)))
    (set-layer-keeper-version! k (add1 (layer-keeper-version k))))
  (set-layer-keeper-ops! k ops) (set-layer-keeper-box! k box)
  k)
;; el and what is in it alone, with its top left at the frame's.
(define (root-paint-element! r el frame)
  (define b (element-bounds el))
  ;; el is an overlay's: its bounds are in the surface's coordinates, as what the effects cover is
  (paint-on! frame
    (lambda (g)
      (call-with-translation g (- (rect-x b)) (- (rect-y b))
        (lambda () (paint-element el g b 0 0 #f (scene (root-effects r) (effect-covers r '()) '() (hasheq))))))))
