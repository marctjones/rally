#lang racket/base
;; The test backend meets the host contract (rally #118), and the contract refuses what is not one.
(require rackunit "host-contract.rkt" "../host/native/backend.rkt" "../host/native/test-backend.rkt")

(define-values (b control) (make-test-backend))
(check-host-contract b #:clipboard? #t)

(test-case "the contract names what a host gave wrongly"
  (check-exn #rx"host-pointer" (lambda () (host-pointer 'w 'pointer-sideways 0 0 #f 0 '())))
  (check-exn #rx"host-text" (lambda () (host-text 'w 'commit #f 0 0)))
  (define h ((backend-open-window b) "t" 100 100 void))
  (check-exn exn:fail:contract? (lambda () ((backend-window-present! b) h 'no-bitmap '())))
  (check-exn exn:fail:contract? (lambda () ((backend-window-set-menu-bar! b) h '("File")))))
