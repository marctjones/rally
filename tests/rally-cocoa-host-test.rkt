#lang racket/base
;; The Cocoa host (macOS; rally #52): a Rally window on AppKit with no racket/gui. AppKit and
;; racket/gui cannot share a process, and `raco test tests` runs every file in one, so on macOS this
;; runs macos/cocoa-host-checks.rkt and macos/input-checks.rkt, each in a child process with RALLY_HOST=cocoa; elsewhere it checks
;; nothing. It needs RALLY_ON_SCREEN=1, or RALLY_HIDDEN=1, with which its windows are not seen (on-screen.rkt).
(require rackunit racket/system racket/runtime-path compiler/find-exe "on-screen.rkt")
(define-runtime-path checks "macos/cocoa-host-checks.rkt")
(define-runtime-path input-checks "macos/input-checks.rkt")
(define-runtime-path visible-checks "macos/visible-checks.rkt")
(define-runtime-path facade "../host/window.rkt")

(define run? (and (eq? (system-type 'os) 'macosx) (on-screen? "the Cocoa host's checks")))
(define run-visible? (and (eq? (system-type 'os) 'macosx) (on-screen? "the check of a native menu and an open panel" #:hidden? #f)))
;; Whether the checks in file pass, on the Cocoa host in a process of their own, which never takes the keyboard.
(define (passes? file)
  (define env (environment-variables-copy (current-environment-variables)))
  (for ([kv '(("RALLY_HOST" . "cocoa") ("RALLY_NO_ACTIVATE" . "1"))])
    (environment-variables-set! env (string->bytes/utf-8 (car kv)) (string->bytes/utf-8 (cdr kv))))
  (parameterize ([current-environment-variables env])
    (system* (find-exe) "-l-" "raco" "test" "-y" (path->string file))))

(when run?
  (test-case "the Cocoa host's checks pass in a process of their own"
    (check-true (passes? checks)))
  (test-case "passwords, scrolling, a narrow window and a grid's cell editor, in a process of their own"
    (check-true (passes? input-checks))))

(when run-visible?
  (test-case "a native menu and an open panel, in a process of their own"
    (check-true (passes? visible-checks))))

(when run?
  (test-case "with RALLY_HOST unset and no racket/gui loaded, macOS gets the Cocoa host"
    (define env (environment-variables-copy (current-environment-variables)))
    (environment-variables-set! env #"RALLY_HOST" #f)
    (define out (open-output-string))
    (parameterize ([current-environment-variables env] [current-output-port out])
      (system* (find-exe) "-e" (format "(display ((dynamic-require (string->path ~s) 'current-host)))"
                                       (path->string facade))))
    (check-equal? (get-output-string out) "cocoa")))
