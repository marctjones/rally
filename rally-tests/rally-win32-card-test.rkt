#lang racket/base
;; Windows' windows drawn with Direct3D 12, which only RALLY_GPU turns on: windows/win32-card-checks.rkt, in a process of its own. Elsewhere this checks nothing.
(require rackunit racket/system racket/runtime-path compiler/find-exe)
(define-runtime-path checks "windows/win32-card-checks.rkt")
(when (and (eq? (system-type 'os) 'windows) (getenv "RALLY_ON_SCREEN"))
  (test-case "windows drawn with Direct3D show what the processor would draw"
    (define env (environment-variables-copy (current-environment-variables)))
    (environment-variables-set! env #"RALLY_HOST" #"win32")
    (environment-variables-set! env #"RALLY_GPU" #"any")
    (check-true (parameterize ([current-environment-variables env])
                  (system* (find-exe) "-l-" "raco" "test" (path->string checks))))))
