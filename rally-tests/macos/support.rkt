#lang racket/base
;; What the Cocoa checks share: the host's own bindings by name, turns of the loop, and mouse events as the window
;; server sends them.
(require ffi/unsafe ffi/unsafe/objc racket/runtime-path "../../rally/private/windows/window.rkt")
(provide cocoa from settle step-until post-mouse!)
(define-runtime-path cocoa "../../rally/private/host/cocoa")
(current-host-loop 'stepped)   ; the checks turn the loop, and look between its turns

(define (from file name) (dynamic-require (build-path cocoa file) name))
(define _NSPoint (from "ffi.rkt" '_NSPoint))
(define make-NSPoint (from "ffi.rkt" 'make-NSPoint))
(define _NSUInteger _ulong)
(define _NSInteger _long)
(define NSEvent (objc_lookUpClass "NSEvent"))

(define (settle [n 6]) (for ([_ (in-range n)]) (run-host-step! #:timeout 0.02)))
;; Mouse events in a window's own coordinates, put in AppKit's queue as the window server puts them, so the loop
;; AppKit runs while the button is down takes the later ones
(define (post-mouse! win type x y)
  (tellv (tell (objc_lookUpClass "NSApplication") sharedApplication) postEvent:
         (tell NSEvent mouseEventWithType: #:type _NSUInteger type location: #:type _NSPoint (make-NSPoint (exact->inexact x) (exact->inexact y))
               modifierFlags: #:type _NSUInteger 0 timestamp: #:type _double (/ (current-inexact-monotonic-milliseconds) 1000.0)
               windowNumber: #:type _NSInteger (tell #:type _NSInteger win windowNumber) context: #f
               eventNumber: #:type _NSInteger 0 clickCount: #:type _NSInteger 1 pressure: #:type _float 1.0)
         atStart: #:type _BOOL #f))
;; Turns the loop until done?, for at most ms
(define (step-until done? ms)
  (define limit (+ (current-inexact-monotonic-milliseconds) ms))
  (let loop () (unless (or (done?) (> (current-inexact-monotonic-milliseconds) limit)) (run-host-step! #:timeout 0.02) (loop))))
