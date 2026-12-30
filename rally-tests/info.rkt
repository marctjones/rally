#lang info
;; An install needs no tests
(define compile-omit-paths 'all)
;; a replay check runs a quarter of the other suites in one process, and the manual's test runs all the manual's examples: each took over
;; five minutes on GitHub's Windows machine
(define test-timeouts '(("rally-replay-check-1-test.rkt" 600) ("rally-replay-check-2-test.rkt" 600)
                        ("rally-replay-check-3-test.rkt" 600) ("rally-replay-check-4-test.rkt" 600)
                        ("rally-manual-test.rkt" 600) ("rally-component-budget-test.rkt" 900)))   ; the budgets, measured only on Linux, take 270 s on a cloud machine alone
