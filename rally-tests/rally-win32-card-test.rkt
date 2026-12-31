#lang racket/base
;; Windows' windows drawn with Direct3D 12, with the software driver that RALLY_GPU=any allows: windows/win32-card-checks.rkt, in a process of its own. Elsewhere this checks nothing.
(require rackunit racket/system racket/runtime-path compiler/find-exe)
(define-runtime-path checks "windows/win32-card-checks.rkt")
(when (and (eq? (system-type 'os) 'windows) (getenv "RALLY_ON_SCREEN"))
  (test-case "windows drawn with Direct3D show what the processor would draw"
    (define env (environment-variables-copy (current-environment-variables)))
    (environment-variables-set! env #"RALLY_HOST" #"win32")
    (environment-variables-set! env #"RALLY_GPU" #"any")
    (check-true (parameterize ([current-environment-variables env])
                  (system* (find-exe) "-l-" "raco" "test" (path->string checks)))))
  (test-case "a program that drew with Direct3D ends well, with its window closed and with it open"
    (define env (environment-variables-copy (current-environment-variables)))
    (environment-variables-set! env #"RALLY_HOST" #"win32")
    (environment-variables-set! env #"RALLY_GPU" #"any")
    (for ([close? '(#t #f)])
      (define program
        `(let* ([from (lambda (name) (dynamic-require 'rally name))] [w ((from 'open-window) ((from 'text) "Hello"))])
           ((from 'call-after) 500 (lambda () ,(if close? '((from 'window-close!) w) '(exit 0))))
           ((from 'wait-for-windows))))
      (check-equal? (parameterize ([current-environment-variables env])
                      (system*/exit-code (find-exe) "-l" "racket/base" "-e" (format "~s" program)))
                    0 (if close? "closed" "open")))))
