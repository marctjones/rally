#lang racket/base
;; windows/window.rkt's headless host (RALLY_HOST=headless): the host is chosen when windows/window.rkt
;; is instantiated, and `raco test rally-tests` runs every file in one process on the gui host, so the
;; checks run in a child process of their own.
(require rackunit racket/system racket/runtime-path compiler/find-exe)
(define-runtime-path checks "headless/host-window-checks.rkt")
(define-runtime-path own-loop-checks "headless/own-loop-checks.rkt")

(define (passes? file)
  (define env (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! env #"RALLY_HOST" #"headless")
  (parameterize ([current-environment-variables env])
    (system* (find-exe) "-l-" "raco" "test" (path->string file))))

(test-case "the headless host's checks pass in a process of their own"
  (check-true (passes? checks)))
(test-case "Rally's own loop, on the headless host, in a process of its own"
  (check-true (passes? own-loop-checks)))
