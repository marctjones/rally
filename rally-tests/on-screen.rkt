#lang racket/base
;; Whether a test or a bench may open windows here. On a Mac they come up over the work of whoever sits at it, so
;; there they need RALLY_ON_SCREEN=1, or RALLY_HIDDEN=1, with which the Cocoa host's windows are there but not seen
;; (host/cocoa/app.rkt). Without either, what needs a window says that it was skipped (rally #309). GTK's
;; and Win32's checks are not held back: they run on a display of their own (xvfb, a headless Weston, a runner).
;;
;;   (on-screen? what #:hidden? [#t]) -> #t, or #f having said on the error port that what was skipped
;;       #:hidden? #f: what shows even under RALLY_HIDDEN, as a native menu does, so only RALLY_ON_SCREEN=1 allows it,
;;       and not beside RALLY_HIDDEN=1
;; Where RALLY_ALL_INSTALLED is 1 nobody is at the screen, so a check that is held back there is a mistake, and raises (rally #451).
(require racket/contract/base)
(provide (contract-out [on-screen? (->* (string?) (#:hidden? boolean?) boolean?)]))
(define (on-screen? what #:hidden? [hidden? #t])
  (define (set? name) (equal? (getenv name) "1"))
  (define yes? (or (not (eq? (system-type 'os) 'macosx))
                   (if hidden?
                       (or (set? "RALLY_ON_SCREEN") (set? "RALLY_HIDDEN"))
                       (and (set? "RALLY_ON_SCREEN") (not (set? "RALLY_HIDDEN"))))))
  (when (and (not yes?) (set? "RALLY_ALL_INSTALLED"))
    (raise-arguments-error 'on-screen? "RALLY_ALL_INSTALLED is 1, so this has to run, and the variables do not let it open windows" "what" what))
  (unless yes?
    (eprintf "rally: skipped, because it opens windows on this Mac's screen: ~a. RALLY_ON_SCREEN=1 runs it~a.\n"
             what (if hidden? ", and RALLY_HIDDEN=1 does without showing them" "")))
  yes?)

(module+ test
  (require rackunit)
  (define (asked on-screen hidden allowed? #:hidden? [hidden? #t])
    (define said (open-output-string))
    (define answer
      (parameterize ([current-environment-variables (environment-variables-copy (current-environment-variables))]
                     [current-error-port said])
        (environment-variables-set! (current-environment-variables) #"RALLY_ON_SCREEN" on-screen)
        (environment-variables-set! (current-environment-variables) #"RALLY_HIDDEN" hidden)
        (environment-variables-set! (current-environment-variables) #"RALLY_ALL_INSTALLED" #f)
        (on-screen? "the checks" #:hidden? hidden?)))
    (check-equal? answer allowed?)
    (check-equal? (regexp-match? #rx"skipped.*the checks" (get-output-string said)) (not allowed?)))
  (define elsewhere? (not (eq? (system-type 'os) 'macosx)))
  (asked #f #f elsewhere?)
  (asked #"0" #"0" elsewhere?)
  (asked #"1" #f #t)
  (asked #f #"1" #t)
  (asked #"1" #f #t #:hidden? #f)
  (asked #f #"1" elsewhere? #:hidden? #f)
  (asked #"1" #"1" elsewhere? #:hidden? #f))
