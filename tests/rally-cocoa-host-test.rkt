#lang racket/base
;; The Cocoa host (macOS; rally #52): a Rally window on AppKit with no racket/gui. AppKit and
;; racket/gui cannot share a process, and `raco test tests` runs every file in one, so on macOS this
;; runs macos/cocoa-host-checks.rkt in a child process with RALLY_HOST=cocoa; elsewhere it checks
;; nothing. It needs RALLY_ON_SCREEN=1 (on-screen.rkt).
(require rackunit racket/system racket/runtime-path compiler/find-exe "on-screen.rkt")
(define-runtime-path checks "macos/cocoa-host-checks.rkt")
(define-runtime-path facade "../host/window.rkt")

(define run? (and (eq? (system-type 'os) 'macosx) (on-screen? "the Cocoa host's checks")))

(when run?
  (test-case "the Cocoa host's checks pass in a process of their own"
    (define env (environment-variables-copy (current-environment-variables)))
    (for ([kv '(("RALLY_HOST" . "cocoa") ("RALLY_NO_ACTIVATE" . "1"))])
      (environment-variables-set! env (string->bytes/utf-8 (car kv)) (string->bytes/utf-8 (cdr kv))))
    (check-true (parameterize ([current-environment-variables env])
                  (system* (find-exe) "-l-" "raco" "test" (path->string checks))))))

(when run?
  (test-case "with RALLY_HOST unset and no racket/gui loaded, macOS gets the Cocoa host"
    (define env (environment-variables-copy (current-environment-variables)))
    (environment-variables-set! env #"RALLY_HOST" #f)
    (define out (open-output-string))
    (parameterize ([current-environment-variables env] [current-output-port out])
      (system* (find-exe) "-e" (format "(display ((dynamic-require (string->path ~s) 'current-host)))"
                                       (path->string facade))))
    (check-equal? (get-output-string out) "cocoa")))
