#lang racket/base
;; The test backend meets the host contract (rally #118), and the contract refuses what is not one.
(require rackunit "host-contract.rkt" "../rally/private/host/native/backend.rkt" "../rally/private/host/native/test-backend.rkt")

(define-values (b control) (make-test-backend))
(check-host-contract b #:clipboard? #t #:in-memory? #t)

(test-case "the contract names what a host gave wrongly"
  (check-exn #rx"host-pointer" (lambda () (make-host-pointer 'w 'pointer-sideways 0 0)))
  (check-exn #rx"host-text" (lambda () (host-text 'w 'commit #f 0 0)))
  (define-values (b _control) (make-test-backend #:menu-bar? #t))
  (define h ((backend-open-window b) (make-window-options "t" 100 100)))
  (check-exn #rx"make-window-options" (lambda () (make-window-options "t" 100 100 #:min-width -1)))
  (check-exn exn:fail:contract? (lambda () ((backend-window-present! b) h 'no-bitmap '())))
  (check-exn exn:fail:contract? (lambda () ((backend-window-set-menu-bar! b) h '("File")))))
