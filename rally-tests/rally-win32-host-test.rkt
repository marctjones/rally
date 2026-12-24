#lang racket/base
;; Windows gets the Win32 host (rally #54); elsewhere this checks nothing. The host's own checks are
;; windows/win32-host-checks.rkt, which is run by itself, not beside other tests: they use the real pointer and keyboard and
;; change the person's settings, which every program on the desktop shares.
(require rackunit racket/system racket/runtime-path compiler/find-exe)
(define-runtime-path facade "../rally/private/windows/window.rkt")

(when (eq? (system-type 'os) 'windows)
  (test-case "with RALLY_HOST unset, Windows gets the Win32 host"
    (define env (environment-variables-copy (current-environment-variables)))
    (environment-variables-set! env #"RALLY_HOST" #f)
    (define out (open-output-string))
    (parameterize ([current-environment-variables env] [current-output-port out])
      (system* (find-exe) "-e" (format "(display ((dynamic-require (string->path ~s) 'current-host)))"
                                       (path->string facade))))
    (check-equal? (get-output-string out) "win32")))
