#lang racket/base
;; Whether a test or a bench may open windows here. On a Mac they come up over the work of whoever sits at it, so
;; there they need RALLY_ON_SCREEN=1, and without it what needs a window says that it was skipped (rally #309). GTK's
;; and Win32's checks are not held back: they run on a display of their own (xvfb, a headless Weston, a runner).
;;
;;   (on-screen? what) -> #t, or #f having said on the error port that what was skipped
(require racket/contract/base)
(provide (contract-out [on-screen? (-> string? boolean?)]))
(define (on-screen? what)
  (define yes? (or (not (eq? (system-type 'os) 'macosx)) (equal? (getenv "RALLY_ON_SCREEN") "1")))
  (unless yes?
    (eprintf "rally: skipped, because it opens windows on this Mac's screen: ~a. RALLY_ON_SCREEN=1 runs it.\n" what))
  yes?)

(module+ test
  (require rackunit)
  (define (asked value os-allows?)
    (define said (open-output-string))
    (define answer
      (parameterize ([current-environment-variables (environment-variables-copy (current-environment-variables))]
                     [current-error-port said])
        (environment-variables-set! (current-environment-variables) #"RALLY_ON_SCREEN" value)
        (on-screen? "the checks")))
    (check-equal? answer os-allows?)
    (check-equal? (regexp-match? #rx"skipped.*the checks" (get-output-string said)) (not os-allows?)))
  (define elsewhere? (not (eq? (system-type 'os) 'macosx)))
  (asked #f elsewhere?)
  (asked #"0" elsewhere?)
  (asked #"1" #t))
