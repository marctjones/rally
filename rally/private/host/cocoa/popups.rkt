#lang racket/base
;; Popups (layer 3, macOS only), each a panel that is a child of its window.
;;   cocoa-popups               what the backend gives for them
;;   (place-of-backdrop w b)    the panel or the window that a backdrop lies behind, for backdrop.rkt
(require "ffi.rkt" "app.rkt" "../native/backend.rkt" "../../base/geom.rkt" "present.rkt"
         (only-in "../../drawing/material.rkt" backdrop-rect backdrop-popup?) "window-state.rkt" "displays.rkt" "view.rkt")
(provide NSBackingStoreBuffered popup-close! cocoa-popups place-of-backdrop)

(import-class NSColor NSPanel)

 (define NSBackingStoreBuffered 2)

(define NSWindowStyleMaskNonactivatingPanel (arithmetic-shift 1 7))

;; What is free of the window's display, in the window's points.
(define (room-around w)
  (define nswin (window-ns-window w))
  (define sc (or (tell nswin screen) (car (ns-screens))))
  (define f (tell #:type _NSRect sc visibleFrame))
  (define o (on-screen w 0 0))
  (rect (- (NSPoint-x (NSRect-origin f)) (NSPoint-x o))
        (- (NSPoint-y o) (+ (NSPoint-y (NSRect-origin f)) (NSSize-height (NSRect-size f))))
        (NSSize-width (NSRect-size f)) (NSSize-height (NSRect-size f))))
;; A point of the window's on the screen, whose y goes up.
(define (on-screen w x y)
  (define in-window (tell #:type _NSPoint (window-ns-view w) convertPoint: #:type _NSPoint
                          (make-NSPoint (exact->inexact x) (exact->inexact y)) toView: #f))
  (tell #:type _NSPoint (window-ns-window w) convertPointToScreen: #:type _NSPoint in-window))

(define (popup-room w)
  (with-autorelease (let ([r (room-around w)]) (values (rect-w r) (rect-h r)))))

;; It takes neither the keyboard nor the application's activation, and is shown with its first frame.
(define (popup-open! w anchor pw ph placement direction margins)
  (with-autorelease
    (define frame (make-NSRect (make-NSPoint 0.0 0.0) (make-NSSize (exact->inexact pw) (exact->inexact ph))))
    (define panel (tell (tell NSPanel alloc)
                        initWithContentRect: #:type _NSRect frame
                        styleMask: #:type _NSUInteger NSWindowStyleMaskNonactivatingPanel   ; and no title: borderless
                        backing: #:type _NSUInteger NSBackingStoreBuffered
                        defer: #:type _BOOL #f))
    (tellv panel setReleasedWhenClosed: #:type _BOOL #f)
    (tellv panel setOpaque: #:type _BOOL #f)
    (tellv panel setBackgroundColor: (tell NSColor clearColor))
    (tellv panel setHasShadow: #:type _BOOL #f)
    (tellv panel setHidesOnDeactivate: #:type _BOOL #f)
    (tellv panel setMovable: #:type _BOOL #f)
    (tellv panel setAcceptsMouseMovedEvents: #:type _BOOL #t)
    (define view (add-view! panel frame))
    (define p (popup w panel view (make-presenter view) 0 0 pw ph margins #f))
    (set-ivar! view owner w)
    (set-ivar! view popup p)
    (set-window-popups! w (cons p (window-popups w)))
    (popup-place! p anchor pw ph placement direction margins)
    p))
(define (popup-place! p anchor pw ph placement direction margins)
  (with-autorelease
    (define w (popup-window p))
    (define-values (x y) (popup-position anchor pw ph (room-around w) #:placement placement #:direction direction))
    (set-popup-x! p x) (set-popup-y! p y) (set-popup-w! p pw) (set-popup-h! p ph) (set-popup-margins! p margins)
    (define-values (left top right bottom) (apply values margins))
    (define corner (on-screen w (- x left) (+ y ph bottom)))
    (tellv (popup-ns-panel p) setFrame: #:type _NSRect
           (make-NSRect corner (make-NSSize (exact->inexact (+ pw left right)) (exact->inexact (+ ph top bottom)))) display: #:type _BOOL #f)))
(define (popup-present! p f damage)
  (with-autorelease
    (define shown? (present-frame! (popup-presenter p) f damage))
    (unless (or (popup-on? p) (not shown?))
      (set-popup-on?! p #t)
      (show-child! (popup-ns-panel p) (window-ns-window (popup-window p))))
    shown?))
(define (popup-close! p)
  (define w (popup-window p))
  (when (memq p (window-popups w))
    (with-autorelease
      (set-window-popups! w (remq p (window-popups w)))
      (set-ivar! (popup-ns-view p) owner #f)
      (define panel (popup-ns-panel p))
      (when (popup-on? p) (tellv (window-ns-window w) removeChildWindow: panel))
      (tellv panel orderOut: #f)
      (tellv panel close)
      (release-presenter! (popup-presenter p))
      (tellv panel release))))

;; For make-backend.
(define cocoa-popups
  (popup-surfaces popup-room popup-open! popup-place! (lambda (p) (values (popup-x p) (popup-y p)))
                  #f popup-present! popup-close!))

;; What a backdrop of w's lies behind: the window, or the popup that holds the middle of it.
(define (place-of-backdrop w b)
  (define r (backdrop-rect b))
  (define-values (mx my) (values (+ (rect-x r) (/ (rect-w r) 2)) (+ (rect-y r) (/ (rect-h r) 2))))
  (define p
    (and (backdrop-popup? b)
         (findf (lambda (p) (rect-contains? (rect (popup-x p) (popup-y p) (popup-w p) (popup-h p)) mx my)) (window-popups w))))
  (cond [p (values (popup-ns-panel p) (popup-ns-view p) (popup-left p) (popup-top p))]
        [(or (window-closed? w) (backdrop-popup? b)) (values #f #f #f #f)]
        [else (values (window-ns-window w) (window-ns-view w) 0 0)]))
