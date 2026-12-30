#lang racket/base
;; Which window has the keyboard after one closes (#723). It needs the keyboard itself, so unlike the other checks it takes it, and runs only
;; with RALLY_ON_SCREEN=1.
(require rackunit ffi/unsafe/objc
         "../../rally/private/mechanisms/layout.rkt" "../../rally/private/elements/text.rkt" "../../rally/private/theme/default.rkt" "../../rally/private/windows/window.rkt"
         (only-in "../../rally/private/host/native/driver.rkt" native-window-handle) "../on-screen.rkt" "support.rkt")
(unless (on-screen? "the check of who gets the keyboard" #:hidden? #f) (exit 0))
(define nswin-of (from "backend.rkt" 'window-ns-window))

(test-case "the keyboard goes from a window that closes to its owner, or else to the window used last (#723)"
  (define (open title [owner #f]) (begin0 (open-window (column (text title)) #:title title #:width 260 #:height 120 #:theme light-theme #:owner owner) (settle)))
  (define (ns w) (nswin-of (native-window-handle w)))
  (define (key? w) (tell #:type _BOOL (ns w) isKeyWindow))
  (define (until-key? w) (for/or ([_ (in-range 40)]) (settle 3) (key? w)))
  (define (use! w) (tellv (ns w) makeKeyAndOrderFront: #f) (check-true (until-key? w) "this test needs the keyboard"))
  (define-values (plan notes) (values (open "Rally plan") (open "Rally notes")))
  (define find (open "Rally find" plan))
  (use! notes) (use! find)
  (window-close! find)
  (check-true (until-key? plan) "its owner, though another was used since")
  (define last (open "Rally last"))
  (use! notes) (use! plan) (use! last)
  (window-close! last)
  (check-true (until-key? plan) (format "the one used last, and not ~a" (for/list ([w (list notes plan)] [name '(notes plan)] #:when (key? w)) name)))
  (define aside (open "Rally aside"))
  (use! notes)
  (window-close! aside)
  (settle 10)
  (check-true (key? notes) "one that has not the keyboard gives none away")
  (window-close! notes) (window-close! plan)
  (settle))
