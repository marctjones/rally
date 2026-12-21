#lang racket/base
;; The Win32 host (Windows; rally #54): a Rally window on user32 and gdi32 with no racket/gui. It owns
;; the process's message loop, and `raco test tests` runs every file in one process, so on Windows
;; this runs windows/win32-host-checks.rkt in a child process with RALLY_HOST=win32; elsewhere it
;; checks nothing.
(require rackunit racket/system racket/runtime-path compiler/find-exe)
(define-runtime-path checks "windows/win32-host-checks.rkt")
(define-runtime-path facade "../host/window.rkt")

(when (eq? (system-type 'os) 'windows)
  (test-case "the Win32 host's checks pass in a process of their own"
    (define env (environment-variables-copy (current-environment-variables)))
    (for ([kv '(("RALLY_HOST" . "win32") ("RALLY_NO_ACTIVATE" . "1"))])
      (environment-variables-set! env (string->bytes/utf-8 (car kv)) (string->bytes/utf-8 (cdr kv))))
    (check-true (parameterize ([current-environment-variables env])
                  (system* (find-exe) "-l-" "raco" "test" (path->string checks)))))

  (test-case "with RALLY_HOST unset, Windows gets the Win32 host"
    (define env (environment-variables-copy (current-environment-variables)))
    (environment-variables-set! env #"RALLY_HOST" #f)
    (define out (open-output-string))
    (parameterize ([current-environment-variables env] [current-output-port out])
      (system* (find-exe) "-e" (format "(display ((dynamic-require (string->path ~s) 'current-host)))"
                                       (path->string facade))))
    (check-equal? (get-output-string out) "win32")))
