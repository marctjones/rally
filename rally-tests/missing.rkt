#lang racket/base
;; What a check says when it cannot run here (rally #451).
;;
;;   (missing! what)   the check needs something that this machine does not have: a program, a library, a display. It is skipped, and
;;       says so. Where RALLY_ALL_INSTALLED is 1, as on GitHub's machines, everything is meant to be there, and it fails
;;   (skip why)        the check has nothing to say here, whatever is installed: another kind of display server, or a state of the
;;       desktop that is the person's
(require racket/contract/base rackunit)
(provide (contract-out [missing! (-> string? any)] [skip (-> string? void?)]))

(define (skip why) (eprintf "rally: skipped: ~a\n" why))
(define (missing! what)
  (skip what)
  (when (equal? (getenv "RALLY_ALL_INSTALLED") "1") (fail (string-append "skipped, though everything should be installed here: " what))))

(module+ test
  (define (said installed what)
    (define out (open-output-string))
    (define failed? #f)
    (parameterize ([current-environment-variables (environment-variables-copy (current-environment-variables))]
                   [current-error-port out]
                   [current-check-around (lambda (thunk) (with-handlers ([exn:test:check? (lambda (_) (set! failed? #t))]) (thunk)))])
      (environment-variables-set! (current-environment-variables) #"RALLY_ALL_INSTALLED" installed)
      (what "a tool"))
    (list (get-output-string out) failed?))
  (check-equal? (said #f missing!) '("rally: skipped: a tool\n" #f))
  (check-equal? (said #"1" missing!) '("rally: skipped: a tool\n" #t))
  (check-equal? (said #"1" skip) '("rally: skipped: a tool\n" #f)))
