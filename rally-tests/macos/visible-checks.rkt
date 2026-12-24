#lang racket/base
;; What shows on the screen whatever RALLY_HIDDEN says, apart from the other checks, and run only with
;; RALLY_ON_SCREEN=1: a native menu, whose window AppKit makes, a window that fills the screen for a moment, and one open
;; panel, which another process of the system's makes (#309). The panel is in a new folder with one file, so it shows none of the person's.
(require "../temp.rkt" rackunit racket/file ffi/unsafe ffi/unsafe/objc
         "../../rally/private/mechanisms/layout.rkt" "../../rally/private/elements/text.rkt" "../../rally/private/theme/default.rkt" "../../rally/private/windows/window.rkt"
         (only-in "../../rally/private/host/native/driver.rkt" native-window-handle) "../on-screen.rkt" "support.rkt")
(unless (on-screen? "the check of a native menu and an open panel" #:hidden? #f) (exit 0))
(define _NSPoint (from "ffi.rkt" '_NSPoint))
(define make-NSPoint (from "ffi.rkt" 'make-NSPoint))
(define NSPoint-x (from "ffi.rkt" 'NSPoint-x))
(define NSPoint-y (from "ffi.rkt" 'NSPoint-y))
(define _NSRect (from "ffi.rkt" '_NSRect))
(define _NSString (from "ffi.rkt" '_NSString))
(define ns->string (from "ffi.rkt" 'ns->string))
(define view-of (from "backend.rkt" 'window-ns-view))
(define nswin-of (from "backend.rkt" 'window-ns-window))

;; Its timers close the menu, so it needs turns
(unless (equal? (getenv "RALLY_NO_TURNS") "1")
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
  (window-close! w2) (settle)))

(test-case "a window that leaves full screen goes back to its own place (#252)"
  (define w (open-window (column #:grow 1 (text "Rally's check of full screen: it leaves by itself")) #:title "Rally full screen"
                         #:width 400 #:height 300 #:x 300 #:y 120 #:theme light-theme))
  (settle)
  (define before (window-placement w))
  (define (state) (placement-state (window-placement w)))
  (window-set-fullscreen! w #t)
  (step-until (lambda () (eq? (state) 'fullscreen)) 5000)
  (check-eq? (state) 'fullscreen)
  (settle 60)   ; AppKit refuses to leave while it is still entering
  (window-set-fullscreen! w #f)
  (step-until (lambda () (equal? (window-placement w) before)) 8000)
  (settle 30)
  (check-equal? (window-placement w) before)
  (window-close! w) (settle))

(test-case "an open panel is a sheet on the window, in the folder asked for; cancelling it answers #f"
  (define dir (make-temporary-directory "rally-panel-~a"))
  (dynamic-wind
   void
   (lambda ()
     (display-to-file "a note" (build-path dir "note.md"))
     (define w2 (open-window (column #:grow 1 (text "panel")) #:title "Rally panel" #:width 640 #:height 420 #:theme light-theme))
     (define win2 (nswin-of (native-window-handle w2)))
     (settle)
     (define got 'none)
     (choose-file w2 'open (lambda (paths) (set! got paths)) #:title "Rally's check: it closes by itself" #:directory dir
                  #:filters '(("Markdown" ("*.md"))))
     (step-until (lambda () (tell win2 attachedSheet)) 5000)
     (define sheet (tell win2 attachedSheet))
     (check-not-false sheet)
     (when sheet
       (check-equal? (file-or-directory-identity (ns->string (tell (tell sheet directoryURL) path))) (file-or-directory-identity dir))
       (check-equal? (tell #:type _long (tell sheet allowedContentTypes) count) 1 "the filter's type, as content types (#76)")
       (tellv sheet cancel: #f)
       (step-until (lambda () (not (eq? got 'none))) 5000)
       (check-false got))
     (window-close! w2) (settle))
   (lambda () (delete-directory/files dir))))
