#lang racket/base
;; What needs a native menu open. It shows on the screen, whatever RALLY_HIDDEN says, because AppKit makes a menu's
;; window (#309); so it is apart from cocoa-host-checks.rkt, and needs RALLY_ON_SCREEN=1.
(require rackunit ffi/unsafe ffi/unsafe/objc
         "../../layout.rkt" "../../elements/text.rkt" "../../theme/default.rkt" "../../host/window.rkt"
         (only-in "../../host/native/driver.rkt" native-window-handle) "../on-screen.rkt" "support.rkt")
(unless (on-screen? "the check of an open native menu" #:hidden? #f) (exit 0))
(define _NSPoint (from "ffi.rkt" '_NSPoint))
(define make-NSPoint (from "ffi.rkt" 'make-NSPoint))
(define NSPoint-x (from "ffi.rkt" 'NSPoint-x))
(define NSPoint-y (from "ffi.rkt" 'NSPoint-y))
(define _NSRect (from "ffi.rkt" '_NSRect))
(define _NSString (from "ffi.rkt" '_NSString))
(define ns->string (from "ffi.rkt" 'ns->string))
(define view-of (from "backend.rkt" 'window-ns-view))
(define nswin-of (from "backend.rkt" 'window-ns-window))

(test-case "while a native menu is open, timers and threads run (#155)"
  (define w2 (open-window (column #:grow 1 (text "menu")) #:title "Rally menu" #:width 200 #:height 120 #:theme light-theme))
  (define v2 (view-of (native-window-handle w2))) (define win2 (nswin-of (native-window-handle w2)))
  (settle)
  (define frame ((from "ffi.rkt" 'make-NSRect) (make-NSPoint 20.0 60.0) ((from "ffi.rkt" 'make-NSSize) 120.0 26.0)))
  (define pop (tell (tell (objc_lookUpClass "NSPopUpButton") alloc) initWithFrame: #:type _NSRect frame pullsDown: #:type _BOOL #f))
  (for ([s '("One" "Two")]) (tellv pop addItemWithTitle: #:type _NSString s))
  (tellv v2 addSubview: pop)
  (define at (tell #:type _NSPoint v2 convertPoint: #:type _NSPoint (make-NSPoint 40.0 72.0) toView: #f))
  (define (tracking?)
    (equal? (ns->string (tell (tell (objc_lookUpClass "NSRunLoop") currentRunLoop) currentMode)) "NSEventTrackingRunLoopMode"))
  (define-values (ticks over?) (values 0 #f))
  (define (close-menu!) (unless over? (set! over? #t) (tellv (tell pop menu) cancelTracking)))
  ;; until enough have run, and not for a set time, in which a busy machine runs few
  (define (tick!)
    (when (tracking?) (set! ticks (add1 ticks)))
    (if (> ticks 10) (close-menu!) (call-after 10 tick!)))
  (tick!)
  (post-mouse! win2 1 (NSPoint-x at) (NSPoint-y at))
  (call-after 4000 close-menu!)
  (step-until (lambda () over?) 5000)
  (settle)
  (check-true (> ticks 10) (format "~a timers while the menu was open" ticks))
  ;; again with the program idle: this thread waits, so the only other one is asleep whenever a turn comes
  (settle 30)   ; the first menu has faded
  (define woken 0)
  (define other (thread (lambda ()
                          (let loop ()
                            (sleep 0.01)
                            (when (tracking?) (set! woken (add1 woken)))
                            (when (< woken 20) (loop)))
                          (tellv (tell pop menu) cancelTracking))))
  (post-mouse! win2 1 (NSPoint-x at) (NSPoint-y at))
  (check-not-false (sync/timeout 5 other) "a sleeping thread woke while the menu was open")
  (settle)
  (window-close! w2) (settle))
