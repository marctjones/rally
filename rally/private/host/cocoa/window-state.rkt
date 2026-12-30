#lang racket/base
;; A window and a popup as the Cocoa host has them (layer 3, macOS only), which of them a view is of, and where a point of it is.
(require "ffi.rkt" "present.rkt")
(provide (struct-out window) (struct-out popup) popup-left popup-top popup-presented-argb windows used-windows keep-window! note-used! forget-window!
         window-presented-argb window-present-path scale-of size-of owner-of window-of-view event-point over-window?)

(struct window (ns-window ns-view presenter
                [shown #:mutable]          ; the size of the last frame presented, (cons w h) in points, or #f
                [caret #:mutable]          ; the caret (points, y down) the driver last set, or #f
                [composition #:mutable]    ; (vector text start length) or #f
                [accessibility #:mutable]  ; accessibility.rkt's bridge, or #f
                clock link                 ; native/frame-clock.rkt's clock, and the display link that ticks it, or #f
                [closed? #:mutable]
                [cursor #:mutable]         ; the pointer's shape over the view, a cursor.rkt name
                [normal #:mutable]         ; the frame to go back to, while it is zoomed or in full screen, or #f
                [sent? #:mutable]          ; whether set-fullscreen! moved it to the display it fills
                [drag-in #:mutable]        ; what the drag over it carries: a drag-data, 'own, or #f
                [answer #:mutable]         ; what the driver last answered it, or 'asked
                [popups #:mutable]))       ; newest first
;; A popup: a panel that is the window's child, so it moves and hides with it. x and y are in the window's points. The panel
;; and its view are larger by margins, on each side; the pointer over those is at a point of the window's outside the popup.
(struct popup (window ns-panel ns-view presenter [x #:mutable] [y #:mutable] [w #:mutable] [h #:mutable] [margins #:mutable] [on? #:mutable]))
(define (popup-left p) (- (popup-x p) (car (popup-margins p))))    ; the corner of its view, in the window's points
(define (popup-top p) (- (popup-y p) (cadr (popup-margins p))))
(define (popup-presented-argb p x y) (presented-argb (popup-presenter p) x y))

(define windows '())       ; the open ones, newest first
(define used-windows '())  ; those of them that had the keyboard, the one that had it last first
(define (keep-window! w) (set! windows (cons w windows)))
(define (note-used! w) (set! used-windows (cons w (remq w used-windows))))
(define (forget-window! w) (set! windows (remq w windows)) (set! used-windows (remq w used-windows)))

(define (window-presented-argb h x y) (presented-argb (window-presenter h) x y))
(define (window-present-path h) (presenter-path (window-presenter h)))

(define (scale-of h) (tell #:type _CGFloat (window-ns-window h) backingScaleFactor))
(define (size-of h)
  (define r (tell #:type _NSRect (window-ns-view h) bounds))
  (values (NSSize-width (NSRect-size r)) (NSSize-height (NSRect-size r))))

(define (owner-of view) (let ([w (get-ivar view owner)]) (and w (not (window-closed? w)) w)))

;; The same for a view whose window may have closed since: the driver knows what to do with an event for that.
(define (window-of-view view) (or (owner-of view) view))

(define (event-point view e)
  (define p (tell #:type _NSPoint view convertPoint: #:type _NSPoint (tell #:type _NSPoint e locationInWindow)
                  fromView: #f))
  (define pop (popup-of view))
  (values (+ (NSPoint-x p) (if pop (popup-left pop) 0)) (+ (NSPoint-y p) (if pop (popup-top pop) 0))))
;; The popup a view is the content of, or #f for a window's own.
(define (popup-of view) (get-ivar view popup))
;; Whether a point of the window's is over its content or a popup of it.
(define (over-window? w x y)
  (define-values (vw vh) (size-of w))
  (define (in? l t rw rh) (and (<= l x) (< x (+ l rw)) (<= t y) (< y (+ t rh))))
  (or (in? 0 0 vw vh)
      (for/or ([p (in-list (window-popups w))]) (in? (popup-x p) (popup-y p) (popup-w p) (popup-h p)))))
