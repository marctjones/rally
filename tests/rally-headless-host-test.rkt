#lang racket/base
;; host/window.rkt's headless host (RALLY_HOST=headless): the host is chosen when host/window.rkt
;; is instantiated, and `raco test tests` runs every file in one process on the gui host, so the
;; checks run in a child process of their own.
(require rackunit racket/system racket/runtime-path compiler/find-exe)
(define-runtime-path checks "headless/host-window-checks.rkt")

(test-case "the headless host's checks pass in a process of their own"
  (define env (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! env #"RALLY_HOST" #"headless")
  (check-true (parameterize ([current-environment-variables env])
                (system* (find-exe) "-l-" "raco" "test" (path->string checks)))))
