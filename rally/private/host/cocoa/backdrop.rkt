#lang racket/base
;; The system's glass behind a window (layer 3, macOS only): tree/backdrop.rkt's service on NSVisualEffectView.
;;
;; A view draws over its own layer, so an effect view cannot lie in RallyView. The first time a window has one, a plain view
;; becomes the window's content, with the effect views at the bottom and RallyView, as large as the window, on top.
;;
;;   (make-cocoa-backdrops place-of)
;;       (place-of window backdrop) -> the NSWindow it is behind, that one's RallyView, and where the view's corner is in the
;;       window's points, x and y; or four times #f when it is gone
(require ffi/unsafe "ffi.rkt" "../../base/geom.rkt" "../../drawing/material.rkt" "../../tree/backdrop.rkt")
(provide make-cocoa-backdrops)
(import-class NSView NSVisualEffectView NSAppearance)

;; NSVisualEffectMaterial, and NSVisualEffectState: a menu's stays bright, the others go quiet with their window
(define materials (hasheq 'window 21 'sidebar 7 'menu 5 'popover 6 'hud 13 'titlebar 3))
(define (state-of name) (if (memq name '(menu popover hud)) 1 0))
(define behind-window 0)
(define below -1)
(define sizable 18)            ; in width and height
(define to-the-top 8)          ; what is below it stretches
(define zero-rect (make-NSRect (make-NSPoint 0.0 0.0) (make-NSSize 0.0 0.0)))

;; An effect view, retained; view: the RallyView it lies under.
(struct pane (backdrop effect view))

(define (make-cocoa-backdrops place-of)
  (define panes (make-weak-hasheq))      ; window -> the panes it has
  (define (show! window backdrops)
    (with-autorelease
      (define-values (left shown)
        (for/fold ([left (hash-ref panes window '())] [shown '()]) ([b (in-list backdrops)])
          (define-values (ns-window view x y) (place-of window b))
          (cond
            [view
             (define known (findf (lambda (p) (and (ptr-equal? (pane-view p) view) (alike? (pane-backdrop p) b))) left))
             (define effect (if known (pane-effect known) (add-effect! (container! ns-window view) view b)))
             (put! effect view (rect-translate (backdrop-rect b) (- x) (- y)))
             (values (if known (remq known left) left) (cons (pane b effect view) shown))]
            [else (values left shown)])))
      (for ([p (in-list left)])
        (tellv (pane-effect p) removeFromSuperview)
        (tellv (pane-effect p) release))
      (if (null? shown) (hash-remove! panes window) (hash-set! panes window shown))))
  (backdrop-service (hash-keys materials) show!))
;; Whether they differ in their place at most
(define (alike? a b) (equal? (struct-copy backdrop a [rect (backdrop-rect b)]) b))

(define (container! ns-window view)
  (define content (tell ns-window contentView))
  (cond
    [(not (ptr-equal? content view)) content]
    [else
     (define all (tell #:type _NSRect view bounds))
     (define box (tell (tell NSView alloc) initWithFrame: #:type _NSRect all))
     (tellv box setWantsLayer: #:type _BOOL #t)
     (tellv view retain)
     (tellv ns-window setContentView: box)       ; which lets go of view
     (tellv view setFrame: #:type _NSRect (tell #:type _NSRect box bounds))
     (tellv view setAutoresizingMask: #:type _NSUInteger sizable)
     (tellv box addSubview: view)
     (tellv view release)
     (tellv ns-window makeFirstResponder: view)
     (tellv box release)
     box]))

(define (add-effect! box view b)
  (define effect (tell (tell NSVisualEffectView alloc) initWithFrame: #:type _NSRect zero-rect))
  (tellv effect setMaterial: #:type _NSInteger (hash-ref materials (backdrop-name b)))
  (tellv effect setBlendingMode: #:type _NSInteger behind-window)
  (tellv effect setState: #:type _NSInteger (state-of (backdrop-name b)))
  (tellv effect setAppearance: (tell NSAppearance appearanceNamed:
                                     #:type _NSString (if (backdrop-dark? b) "NSAppearanceNameDarkAqua" "NSAppearanceNameAqua")))
  (tellv effect setAutoresizingMask: #:type _NSUInteger to-the-top)
  (unless (zero? (backdrop-radius b))
    (tellv effect setWantsLayer: #:type _BOOL #t)
    (define layer (tell effect layer))
    (tellv layer setCornerRadius: #:type _CGFloat (exact->inexact (backdrop-radius b)))
    (tellv layer setMasksToBounds: #:type _BOOL #t))
  (tellv box addSubview: effect positioned: #:type _NSInteger below relativeTo: view)
  effect)
;; r: in view's points, y down; its container's go up
(define (put! effect view r)
  (define high (NSSize-height (NSRect-size (tell #:type _NSRect view bounds))))
  (tellv effect setFrame: #:type _NSRect
         (make-NSRect (make-NSPoint (exact->inexact (rect-x r)) (exact->inexact (- high (rect-bottom r))))
                      (make-NSSize (exact->inexact (rect-w r)) (exact->inexact (rect-h r))))))
