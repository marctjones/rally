#lang racket/base
;; Progress shown again for a window that came later (tree/app-progress.rkt, #569), with a service of the test's own and no host.
(require rackunit "../rally/private/tree/service.rkt" "../rally/private/tree/app-progress.rkt")

(test-case "what shows is shown again, and nothing where nothing goes on"
  (define told '())
  (define p (make-app-progress (lambda (v) (set! told (cons v told)))))
  (set-host-service-source! (lambda (_start?) (list p)) values)
  (app-progress-again! p)
  (check-equal? told '())
  (set-app-progress! 0.5)
  (app-progress-again! p)
  (check-equal? told '(1/2 1/2))
  (set-app-progress! #f)
  (app-progress-again! p)
  (check-equal? told '(#f 1/2 1/2)))
