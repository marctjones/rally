#lang racket/base
;; The Cocoa backend meets the contract of every host's (host-contract.rkt). What cocoa.rkt says holds for this.
(require rackunit
         "../host-contract.rkt" "cocoa.rkt")

;; the backend meets the host contract, with a clipboard of the checks' own
(check-host-contract (from "backend.rkt" 'cocoa-backend) #:clipboard? #t)

(test-case "no racket/gui in the process"
  (check-false (module-declared? 'racket/gui/base #f))
  (check-false (module-declared? 'mred #f)))
