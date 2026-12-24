#lang racket/base
;; Progress on the program's icon (tree/app-progress.rkt, #361), on the headless host.
(require rackunit "../rally/private/windows/window.rkt" "../rally/private/tree/service.rkt" "../rally/private/tree/app-progress.rkt")

(void (putenv "RALLY_HOST" "headless"))

(test-case "it shows whole hundredths, that there is work, or nothing"
  (call-now
   (lambda ()
     (check-false (headless-app-progress))
     (check-true (host-offers? 'app-progress))
     (for ([given (in-list '(0 0.4 0.404 1 busy #f))] [shown (in-list '(0 2/5 2/5 1 busy #f))])
       (check-true (set-app-progress! given))
       (check-equal? (headless-app-progress) shown))
     (check-exn exn:fail:contract? (lambda () (set-app-progress! 40))))))
