#lang racket/base
;; The window of the Cocoa checks: a button and a field, and what sends its view the events that AppKit would. A module that
;; requires this has it open.
(require ffi/unsafe ffi/unsafe/objc
         "../../rally/private/mechanisms/layout.rkt" "../../rally/private/controls/simple.rkt" "../../rally/private/elements/text-field.rkt" "../../rally/private/theme/default.rkt"
         "../../rally/private/windows/window.rkt" (only-in "../../rally/private/host/native/driver.rkt" native-window-handle) "cocoa.rkt")
(provide (all-defined-out) (all-from-out "cocoa.rkt"))

(define clicks 0)
(define ok (button "OK" #:action (lambda () (set! clicks (add1 clicks)))))
(define name (text-field #:value "ab"))
;; the window's tree, and (tree ok* name*) a twin of it for the headless host: an element belongs
;; to one tree, so the twin needs elements of its own
(define (tree [ok ok] [name name]) (column #:padding 10 #:gap 6 #:align 'start ok name))
(set-app-name! "Rally Checks")
(define w (open-window (tree) #:title "Rally on Cocoa" #:width 320 #:height 160 #:theme light-theme))
(define h (native-window-handle w))
(define view (view-of h))
(define nswin (nswin-of h))
(tellv nswin makeKeyWindow)
(settle)
(define r (window-root w))
(define scale (tell #:type _double nswin backingScaleFactor))
(printf "cocoa host: backing scale ~a, presenting through ~a\n" scale (present-path h))

;; a point in the view (y down) as the window's (y up)
(define (window-point x y)
  (tell #:type _NSPoint view convertPoint: #:type _NSPoint (make-NSPoint (exact->inexact x) (exact->inexact y)) toView: #f))
(define (mouse-event type x y)
  (tell NSEvent mouseEventWithType: #:type _NSUInteger type location: #:type _NSPoint (window-point x y)
        modifierFlags: #:type _NSUInteger 0 timestamp: #:type _double 0.0
        windowNumber: #:type _NSInteger (tell #:type _NSInteger nswin windowNumber) context: #f
        eventNumber: #:type _NSInteger 0 clickCount: #:type _NSInteger 1 pressure: #:type _float 1.0))
;; to the view, as NSWindow's sendEvent: hands them on (an accessory application in CI, never
;; active, need not get its window's clicks routed by AppKit)
(define (click! x y)
  (tellv view mouseDown: (mouse-event 1 x y))    ; NSEventTypeLeftMouseDown
  (tellv view mouseUp: (mouse-event 2 x y))      ; NSEventTypeLeftMouseUp
  (settle))
(define (key-event chars code #:flags [flags 0])
  (tell NSEvent keyEventWithType: #:type _NSUInteger 10 location: #:type _NSPoint (make-NSPoint 0.0 0.0)
        modifierFlags: #:type _NSUInteger flags timestamp: #:type _double 0.0
        windowNumber: #:type _NSInteger (tell #:type _NSInteger nswin windowNumber) context: #f
        characters: #:type _NSString chars charactersIgnoringModifiers: #:type _NSString chars
        isARepeat: #:type _BOOL #f keyCode: #:type _ushort code))
(define (type! chars code #:flags [flags 0]) (tellv view keyDown: (key-event chars code #:flags flags)) (settle))
