#lang racket/base
;; A headless host is a window of the driver's that a test turns by hand (rally #458). What it does not do, though the driver does:
;; claim the interface thread, watch its turns, or stay when nothing holds it. No window host is opened here, so there is none
;; that has claimed the interface thread.
(require rackunit "../rally/private/base/interface-thread.rkt" "../rally/private/tree/signal.rkt" "../rally/private/elements/text.rkt"
         "../rally/private/controls/simple.rkt" "../rally/private/theme/default.rkt" "../rally/private/entry/test-kit.rkt"
         "../rally/private/host/headless.rkt")

(define (host el) (make-headless el #:width 200 #:height 80 #:theme light-theme))

(test-case "a test's host makes no thread the interface thread, so any thread may set a signal"
  (define s (signal "before"))
  (define hl (host (text s)))
  (headless-frame! hl)
  (check-false (interface-thread))
  (define raised #f)
  (thread-wait (thread (lambda () (with-handlers ([void (lambda (e) (set! raised e))]) (signal-set! s "after")))))
  (check-false raised)
  (check-true (handle? (find hl #:name "after")))
  (check-false (interface-thread)))

(test-case "what happened to a host comes before what the test kit does to it"
  (define pressed 0)
  (define hl (host (button "Add" (lambda () (set! pressed (add1 pressed))))))
  (click! (find hl #:role 'button))
  (headless-click! hl 10 10)
  (check-equal? pressed 2))

(test-case "a host that nothing holds is let go of, closed or not"
  (define boxes (for/list ([_ 4]) (make-weak-box (host (button "Add" void)))))
  (for ([_ 4]) (collect-garbage))
  (check-equal? (filter values (map weak-box-value boxes)) '()))
