#lang racket/base
;; The Cocoa host (macOS; rally #52): a Rally window on AppKit with no racket/gui. AppKit and
;; racket/gui cannot share a process, and `raco test rally-tests` runs every file in one, so on macOS this
;; runs the files of checks in macos/, each in a child process with RALLY_HOST=cocoa; elsewhere it checks
;; nothing. It needs RALLY_ON_SCREEN=1, or RALLY_HIDDEN=1, with which its windows are not seen (on-screen.rkt).
(require rackunit racket/system racket/runtime-path compiler/find-exe "on-screen.rkt")
(define-runtime-path macos "macos")
(define checks   ; what each file is about, and its name
  '(("the contract of a host" "contract-checks.rkt")
    ("windows" "window-checks.rkt")
    ("the pointer, keys and the input method" "event-checks.rkt")
    ("the menu bar" "menu-checks.rkt")
    ("timers, the clipboard, the appearance, file panels and alerts" "service-checks.rkt")
    ("what VoiceOver is told" "accessibility-checks.rkt")
    ("drag and drop" "drag-checks.rkt")
    ("a window's edge and a drag in AppKit's own loops" "live-drag-checks.rkt")
    ("passwords, scrolling, a narrow window and a grid's cell editor" "input-checks.rkt")))
(define-runtime-path visible-checks "macos/visible-checks.rkt")
(define-runtime-path keyboard-checks "macos/keyboard-checks.rkt")
(define-runtime-path facade "../rally/private/windows/window.rkt")

(define run? (and (eq? (system-type 'os) 'macosx) (on-screen? "the Cocoa host's checks")))
(define run-visible? (and (eq? (system-type 'os) 'macosx) (on-screen? "the check of a native menu and an open panel" #:hidden? #f)))
;; Whether the checks in file pass, on the Cocoa host in a process of their own, which never takes the keyboard, unless that is what they check.
(define (passes? file #:keyboard? [keyboard? #f])
  (define env (environment-variables-copy (current-environment-variables)))
  (for ([kv `(("RALLY_HOST" . "cocoa") ("RALLY_NO_ACTIVATE" . ,(if keyboard? "0" "1")))])
    (environment-variables-set! env (string->bytes/utf-8 (car kv)) (string->bytes/utf-8 (cdr kv))))
  (parameterize ([current-environment-variables env])
    (system* (find-exe) "-l-" "raco" "test" "-y" (path->string file))))

(when run?
  (for ([c (in-list checks)])
    (test-case (string-append "in a process of its own: " (car c))
      (check-true (passes? (build-path macos (cadr c))) (cadr c)))))

(when run-visible?
  (test-case "a native menu and an open panel, in a process of their own"
    (check-true (passes? visible-checks)))
  (test-case "who gets the keyboard from a window that closes, in a process of their own"
    (check-true (passes? keyboard-checks #:keyboard? #t))))

(when run?
  (test-case "with RALLY_HOST unset and no racket/gui loaded, macOS gets the Cocoa host"
    (define env (environment-variables-copy (current-environment-variables)))
    (environment-variables-set! env #"RALLY_HOST" #f)
    (define out (open-output-string))
    (parameterize ([current-environment-variables env] [current-output-port out])
      (system* (find-exe) "-e" (format "(display ((dynamic-require (string->path ~s) 'current-host)))"
                                       (path->string facade))))
    (check-equal? (get-output-string out) "cocoa")))
