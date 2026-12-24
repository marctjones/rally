#lang racket/base
;; What the native hosts ask of Racket beyond its documentation (docs/DESIGN.md §9, "Loops the OS runs
;; itself"): headless/turns-checks.rkt, in a process of its own, on every OS. When this fails after a
;; Racket update, the hosts of macOS and Windows are not safe on that Racket.
(require rackunit racket/system racket/runtime-path compiler/find-exe)
(define-runtime-path checks "headless/turns-checks.rkt")
(define longest 120)   ; seconds; it takes about 10

(test-case "callbacks may give other threads turns, 600 times and more, on this Racket and this OS"
  (define control (list-ref (process*/ports (current-output-port) #f (current-error-port)
                                            (find-exe) "-l-" "raco" "test" (path->string checks))
                            4))
  (define waiter (thread (lambda () (control 'wait))))
  (unless (sync/timeout longest waiter)
    (control 'kill)
    (fail (format "still running after ~a s: a hang" longest)))
  (check-equal? (control 'exit-code) 0))
