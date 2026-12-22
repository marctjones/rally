#lang racket/base
;; The Cocoa host (macOS; rally #52): a Rally window on AppKit with no racket/gui. AppKit and
;; racket/gui cannot share a process, and `raco test tests` runs every file in one, so on macOS this
;; runs macos/cocoa-host-checks.rkt in a child process with RALLY_HOST=cocoa; elsewhere it checks
;; nothing. RALLY_HIDDEN keeps its windows from being seen.
(require rackunit racket/system racket/runtime-path compiler/find-exe)
(define-runtime-path checks "macos/cocoa-host-checks.rkt")
(define-runtime-path menu-checks "macos/native-menu-checks.rkt")
(define-runtime-path facade "../host/window.rkt")

(when (eq? (system-type 'os) 'macosx)
  (test-case "the Cocoa host's checks pass in a process of their own"
    (define env (environment-variables-copy (current-environment-variables)))
    (for ([kv '(("RALLY_HOST" . "cocoa") ("RALLY_HIDDEN" . "1"))])
      (environment-variables-set! env (string->bytes/utf-8 (car kv)) (string->bytes/utf-8 (cdr kv))))
    (check-true (parameterize ([current-environment-variables env])
                  (system* (find-exe) "-l-" "raco" "test" (path->string checks))))))

;; It opens a menu on the screen, so only where nobody is at work, or who is asked for it (#309)
(when (and (eq? (system-type 'os) 'macosx) (equal? (getenv "RALLY_VISIBLE_CHECKS") "1"))
  (test-case "timers and threads run while a native menu is open, in a process of its own"
    (define env (environment-variables-copy (current-environment-variables)))
    (for ([kv '(("RALLY_HOST" . "cocoa") ("RALLY_NO_ACTIVATE" . "1"))])
      (environment-variables-set! env (string->bytes/utf-8 (car kv)) (string->bytes/utf-8 (cdr kv))))
    (environment-variables-set! env #"RALLY_HIDDEN" #f)
    (check-true (parameterize ([current-environment-variables env])
                  (system* (find-exe) "-l-" "raco" "test" "-y" (path->string menu-checks))))))

(when (eq? (system-type 'os) 'macosx)
  (test-case "with RALLY_HOST unset and no racket/gui loaded, macOS gets the Cocoa host"
    (define env (environment-variables-copy (current-environment-variables)))
    (environment-variables-set! env #"RALLY_HOST" #f)
    (define out (open-output-string))
    (parameterize ([current-environment-variables env] [current-output-port out])
      (system* (find-exe) "-e" (format "(display ((dynamic-require (string->path ~s) 'current-host)))"
                                       (path->string facade))))
    (check-equal? (get-output-string out) "cocoa")))
