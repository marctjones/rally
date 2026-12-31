#lang racket/base
;; The mouse, the wheel and a trackpad's gestures, from the view's callbacks (atomic mode: translate, then queue), and the pointer's shape
;; (layer 3, macOS only).
(require ffi/unsafe "ffi.rkt" "app.rkt" "../native/backend.rkt" "../native/event-clock.rkt" (only-in "../../mechanisms/input.rkt" wheel-step wheel-notch)
         "window-state.rkt")
(provide left event-mods mouse wheel pinched rotated swiped set-cursor! ns-cursor)

(import-class NSCursor NSImage NSBitmapImageRep)

;; The pointer goes from the window to a popup of it and back with no leave between.
(define (left view e)
  (define w (owner-of view))
  (when w
    (define-values (x y) (event-point view e))
    (unless (and (pair? (window-popups w)) (over-window? w x y)) (mouse view e 'pointer-leave #f))))
(define (event-mods e) (mods-of (tell #:type _NSUInteger e modifierFlags)))

(define (mouse view e type button)
  (define w (owner-of view))
  (when w
    (define-values (x y) (event-point view e))
    (define clicks (if (memq type '(pointer-down pointer-up)) (max 1 (tell #:type _NSInteger e clickCount)) 1))
    (queue-event! (make-host-pointer w type x y #:button button #:clicks clicks #:mods (event-mods e) #:time (time-of e)))))
;; NSEvent's time is in seconds since the machine started
(define ns-clock (make-event-clock))
(define (time-of e) (event-clock-time! ns-clock (* 1000 (tell #:type _double e timestamp))))

(define (wheel view e)
  (define w (owner-of view))
  (when w
    (define-values (x y) (event-point view e))
    ;; a wheel's deltas are notches; a trackpad's (and a Magic Mouse's), the precise ones, are points
    (define precise? (tell #:type _BOOL e hasPreciseScrollingDeltas))
    (define (steps v) (- (if precise? (/ v wheel-step) (* v wheel-notch))))
    (define dx (steps (tell #:type _CGFloat e scrollingDeltaX)))
    (define dy (steps (tell #:type _CGFloat e scrollingDeltaY)))
    (define phase (scroll-phase e))
    ;; what begins and ends a scroll is told though nothing moved
    (unless (and (zero? dx) (zero? dy) (memq phase '(#f changed momentum)))
      (queue-event! (make-host-wheel w x y #:dx dx #:dy dy #:mods (event-mods e) #:phase phase #:time (time-of e))))))

;; NSEventPhase's bits. Fingers that only rest are PhaseMayBegin (32), which is no part of a scroll.
(define PhaseBegan 1) (define PhaseStationary 2) (define PhaseChanged 4) (define PhaseEnded 8) (define PhaseCancelled 16)
(define (any-bit? n . bits) (not (zero? (bitwise-and n (apply bitwise-ior bits)))))
;; Where e is in a gesture, or #f: one that is given up ends too.
(define (phase-of e)
  (define p (tell #:type _NSUInteger e phase))
  (cond [(any-bit? p PhaseEnded PhaseCancelled) 'ended]
        [(any-bit? p PhaseBegan) 'began]
        [(any-bit? p PhaseChanged PhaseStationary) 'changed]
        [else #f]))
;; Where e is in a scroll, input.rkt's wheel-phase/c. Fingers that rested and were lifted are given up without having
;; begun, and that is no end of anything: scrolling? tells the two apart.
(define scrolling? #f)
(define (scroll-phase e)
  (define after (tell #:type _NSUInteger e momentumPhase))
  (cond [(any-bit? after PhaseEnded PhaseCancelled) 'momentum-ended]
        [(not (zero? after)) 'momentum]
        [else (define phase (phase-of e))
              (define was? scrolling?)
              (when phase (set! scrolling? (not (eq? phase 'ended))))
              (and (or was? (not (eq? phase 'ended))) phase)]))

;; AppKit says how much each event changes: a part to add to the scale, and degrees, counterclockwise.
(define (gesture view e type #:phase [phase #f] #:scale [scale 1] #:angle [angle 0] #:direction [direction #f])
  (define w (owner-of view))
  (when w
    (define-values (x y) (event-point view e))
    (queue-event! (make-host-gesture w type x y #:phase phase #:scale scale #:angle angle #:direction direction
                                     #:mods (event-mods e) #:time (time-of e)))))
(define least-scale 0.01)   ; a scale is never 0 or less
(define (pinched view e)
  (gesture view e 'pinch #:phase (phase-of e) #:scale (max least-scale (+ 1.0 (tell #:type _CGFloat e magnification)))))
(define (rotated view e) (gesture view e 'rotate #:phase (phase-of e) #:angle (- (tell #:type _float e rotation))))
(define (swiped view e)
  (define dx (tell #:type _CGFloat e deltaX))
  (define dy (tell #:type _CGFloat e deltaY))
  (define direction (cond [(positive? dx) 'left] [(negative? dx) 'right] [(positive? dy) 'up] [(negative? dy) 'down] [else #f]))
  (when direction (gesture view e 'swipe #:direction direction)))

;; The pointer's shape: the whole view is one cursor rectangle, so AppKit keeps it while the window is key and gives
;; the arrow back outside. It looks at the rectangles again only later, and not during a drag, so a shape that
;; changes under the pointer is also set at once.
(define (set-cursor! w shape)
  (with-autorelease
    (define nsw (window-ns-window w)) (define view (window-ns-view w))
    (set-window-cursor! w shape)
    (tellv nsw invalidateCursorRectsForView: view)
    (define p (tell #:type _NSPoint view convertPoint: #:type _NSPoint (tell #:type _NSPoint nsw mouseLocationOutsideOfEventStream)
                    fromView: #f))
    (when (and (tell #:type _BOOL nsw isKeyWindow) (over-window? w (NSPoint-x p) (NSPoint-y p)))
      (tellv (ns-cursor shape) set))))
;; A cursor whose picture is clear. NSCursor's own hide holds for the whole screen until it is taken back, and this goes where the
;; cursor rectangle ends.
(define no-cursor #f)
(define (make-no-cursor)
  (define side 16)
  (define pixels
    (tell (tell NSBitmapImageRep alloc)
          initWithBitmapDataPlanes: #:type _pointer #f pixelsWide: #:type _NSInteger side pixelsHigh: #:type _NSInteger side
          bitsPerSample: #:type _NSInteger 8 samplesPerPixel: #:type _NSInteger 4 hasAlpha: #:type _BOOL #t isPlanar: #:type _BOOL #f
          colorSpaceName: #:type _NSString "NSCalibratedRGBColorSpace" bytesPerRow: #:type _NSInteger (* 4 side) bitsPerPixel: #:type _NSInteger 32))
  (memset (tell #:type _pointer pixels bitmapData) 0 (* 4 side side))
  (define image (tell (tell NSImage alloc) initWithSize: #:type _NSSize (make-NSSize 16.0 16.0)))
  (tellv image addRepresentation: pixels)
  (begin0 (tell (tell NSCursor alloc) initWithImage: image hotSpot: #:type _NSPoint (make-NSPoint 0.0 0.0))
          (release pixels)
          (release image)))
;; macOS 15 has cursors for columns and rows; before it, the ones for resizing.
(define (ns-cursor shape)
  (define-syntax-rule (newer sel old)
    (if (tell #:type _BOOL NSCursor respondsToSelector: #:type _SEL (selector sel)) (tell NSCursor sel) (tell NSCursor old)))
  (case shape
    [(text) (tell NSCursor IBeamCursor)]
    [(pointer) (tell NSCursor pointingHandCursor)]
    [(col-resize) (newer columnResizeCursor resizeLeftRightCursor)]
    [(row-resize) (newer rowResizeCursor resizeUpDownCursor)]
    [(crosshair) (tell NSCursor crosshairCursor)]
    [(grab) (tell NSCursor openHandCursor)]
    [(grabbing) (tell NSCursor closedHandCursor)]
    [(not-allowed) (tell NSCursor operationNotAllowedCursor)]
    [(none) (or no-cursor (begin (set! no-cursor (make-no-cursor)) no-cursor))]
    [else (tell NSCursor arrowCursor)]))
