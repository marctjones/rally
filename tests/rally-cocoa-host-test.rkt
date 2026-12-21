#lang racket/base
;; The Cocoa host (macOS; rally #52): a Rally window on AppKit with no racket/gui. AppKit and
;; racket/gui cannot share a process, and `raco test tests` runs every file in one, so on macOS this
;; runs macos/cocoa-host-checks.rkt in a child process with RALLY_HOST=cocoa; elsewhere it checks
;; nothing.
(require rackunit racket/system racket/runtime-path compiler/find-exe)
(define-runtime-path checks "macos/cocoa-host-checks.rkt")

(when (eq? (system-type 'os) 'macosx)
  (test-case "the Cocoa host's checks pass in a process of their own"
    (define env (environment-variables-copy (current-environment-variables)))
    (for ([kv '(("RALLY_HOST" . "cocoa") ("RALLY_NO_ACTIVATE" . "1"))])
      (environment-variables-set! env (string->bytes/utf-8 (car kv)) (string->bytes/utf-8 (cdr kv))))
    (check-true (parameterize ([current-environment-variables env])
                  (system* (find-exe) "-l-" "raco" "test" (path->string checks))))))
