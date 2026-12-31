#lang racket/base
;; The stable names are those that were recorded, each taking what it took then (rally #699, docs/DESIGN.md 13.2). The promise is suspended
;; (#818), so both are empty until it is made again over the new names (#866).
(void (putenv "RALLY_HOST" "headless"))
(require rackunit "../rally-tools/stable.rkt")

(define rule "A stable name may only accept more. If this one does, record it: racket rally-tools/stable.rkt record. If not, the change breaks the promise.")
(test-case "each stable name takes what was promised"
  (define now (stable-signatures))
  (define then (recorded-signatures))
  (check-equal? (map car now) (map car then) "a stable name goes only when Rally's owner says so, and a new one is recorded")
  (for ([was (in-list then)])
    (check-equal? (assq (car was) now) was (format "~a: ~a" (car was) rule))))
