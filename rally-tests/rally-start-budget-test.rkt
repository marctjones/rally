#lang racket/base
;; What a program costs before anybody uses it (rally #367): what is allocated and how many modules are loaded until its
;; first frame, and the memory of its window at rest. On the headless host, in a process of its own (rally-tools/start-bench.rkt,
;; which also gives the time). These figures hardly change from run to run, so a budget is a tenth more than what was
;; measured (macOS arm64, Racket 9.3, 2026-12-22, in the comment). The time was 366 ms then, on a machine at load 7.
;; If one fails, look for what Rally has begun to load before the number is raised, and say in the commit why it is.
(require rackunit "../rally-tools/start-bench.rkt")
(define env (environment-variables-copy (current-environment-variables)))
(environment-variables-set! env #"RALLY_HOST" #"headless")
(define used (parameterize ([current-environment-variables env]) (measure-start)))
(define-check (check-budget what most)
  (define v (hash-ref used what))
  (when (getenv "RALLY_BUDGETS") (printf "~a: ~a of ~a\n" what v most))
  (unless (<= v most) (fail-check (format "~a: ~a, and the budget is ~a" what v most))))
(test-case "until the first frame" (check-budget 'allocated 415) (check-budget 'modules 448))   ; 377 MB, 407
(test-case "a window at rest" (check-budget 'memory 167))                                       ; 152 MB
