#lang racket/base
;; Keeping the display on or the computer awake (tree/keep-awake.rkt, #494), on the headless host.
(require rackunit "../rally/private/windows/window.rkt" "../rally/private/tree/service.rkt" "../rally/private/tree/keep-awake.rkt")

(void (putenv "RALLY_HOST" "headless"))

(define (with-keeper k proc)
  (dynamic-wind (lambda () (set-host-service-source! (lambda (_start?) (list k)) values)) proc
                (lambda () (set-host-service-source! (lambda (_start?) '()) values))))

(test-case "each hold lasts until it is ended, by itself or with its custodian"
  (call-now
   (lambda ()
     (check-true (host-offers? 'keep-awake))
     (check-equal? (headless-kept-awake) '())
     (define show (keep-awake! #:reason "Showing slides"))
     (define c (make-custodian))
     (define export (parameterize ([current-custodian c]) (keep-awake! #:reason "Exporting" #:display? #f)))
     (check-pred awake? show)
     (check-equal? (headless-kept-awake) '(("Showing slides" display) ("Exporting" computer)))
     (let-sleep! show)
     (let-sleep! show)
     (check-equal? (headless-kept-awake) '(("Exporting" computer)))
     (custodian-shutdown-all c)
     (check-equal? (headless-kept-awake) '())
     (let-sleep! export)
     (let-sleep! #f)
     (check-equal? (headless-kept-awake) '()))))

(test-case "a host that has no way to do it answers #f, and nothing is held"
  (define asked 0)
  (with-keeper (make-keeper (lambda (reason display?) (set! asked (add1 asked)) #f))
    (lambda ()
      (check-false (keep-awake! #:reason "Showing slides"))
      (check-equal? (list asked (headless-kept-awake)) '(1 ()))))
  (with-keeper (make-keeper (lambda (reason display?) (set! asked (add1 asked)) void) (lambda () #f))
    (lambda ()
      (check-false (host-offers? 'keep-awake))
      (check-false (keep-awake! #:reason "Showing slides"))
      (check-equal? asked 1))))
