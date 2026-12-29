#lang racket/base
;; The timer (rally-demo/apps/timer.rkt) on the headless host: a notification's button runs its action after the window was closed.
(void (putenv "RALLY_HOST" "headless"))
(require rackunit "../rally-demo/apps/timer.rkt" "../rally/main.rkt" "../rally/system.rkt" (only-in "../rally/test.rkt" headless-notifications headless-click-notification! headless-app-progress))

(test-case "the time ends with no window, and the notification's button starts it again"
  (run-application
   #:id "org.rally.timer-test" #:name "Timer test" #:one-copy? #f #:stay? #t
   (lambda (files)
     (show-everywhere!)
     (define w (open-timer))
     (start-timer! 1/600)                        ; a tenth of a second
     (check-equal? (headless-app-progress) 0)
     (call-soon (lambda () (window-close! w)))
     (define (soon tries thunk) (if (or (pair? (headless-notifications)) (zero? tries)) (thunk) (call-after 50 (lambda () (soon (sub1 tries) thunk)))))
     (soon 200 (lambda ()
                 (dynamic-wind
                  void
                  (lambda ()
                    (check-true (window-closed? w))
                    (define shown (headless-notifications))
                    (check-equal? (map notification-title shown) '("Time is up"))
                    (check-false (headless-app-progress))
                    (check-true (headless-click-notification! (car shown) again))
                    (check-equal? (headless-app-progress) 0)
                    (stop-timer!))
                  quit-application!))))))              ; also when a check fails, or nothing would end it
