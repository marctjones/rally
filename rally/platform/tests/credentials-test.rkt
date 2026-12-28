#lang racket/base
;; The credentials service against the system's store: on macOS a keychain of the test's own (#114), Credential Manager on
;; Windows, the Secret Service on Linux (CI runs it under dbus-run-session with gnome-keyring
;; unlocked). Each run uses a service name of its own and removes what it stored.
(require rackunit racket/file racket/system rally/platform/credentials "../private/credentials-macos.rkt")

(define service (format "org.racket-lang.rally.platform.test.~a" (current-milliseconds)))

(define (round-trip)
  (dynamic-wind
   void
   (lambda ()
     (check-false (credential-ref service "alice"))
     (credential-set! service "alice" "s3cret: ü ✓")
     (check-equal? (credential-ref service "alice") "s3cret: ü ✓")
     (credential-set! service "alice" "replaced")
     (check-equal? (credential-ref service "alice") "replaced")
     (credential-set! service "bob" "other")
     (check-equal? (credential-ref service "alice") "replaced" "accounts are kept apart")
     (check-true (credential-remove! service "alice"))
     (check-false (credential-ref service "alice"))
     (check-false (credential-remove! service "alice"))
     (check-equal? (credential-ref service "bob") "other"))
   (lambda ()
     (credential-remove! service "alice")
     (credential-remove! service "bob"))))

(test-case "the system's store keeps, replaces and removes a secret"
  (cond
    [(eq? (system-type) 'macosx)
     (define dir (make-temporary-directory))
     (define keychain (build-path dir "test.keychain-db"))
     (define (security . args) (check-true (apply system* "/usr/bin/security" args)))
     (define (default) (let ([out (open-output-string)]) (parameterize ([current-output-port out]) (system* "/usr/bin/security" "default-keychain")) (get-output-string out)))
     (define before (default))
     (dynamic-wind
      void
      (lambda ()
        (security "create-keychain" "-p" "test" keychain)
        (security "unlock-keychain" "-p" "test" keychain)
        (parameterize ([current-credentials-backend (macos-credentials-backend #:keychain keychain)])
          (round-trip)
          (credential-set! service "carol" "here")
          (check-true (system* "/usr/bin/security" "find-generic-password" "-s" service "-a" "carol" keychain) "it is in that keychain"))
        (check-equal? (default) before "the default keychain is as it was"))
      (lambda ()
        (security "delete-keychain" keychain)
        (delete-directory/files dir)))]
    [else (round-trip)]))

(test-case "the test backend behaves the same and touches no store"
  (parameterize ([current-credentials-backend (make-test-credentials-backend)])
    (round-trip)))

(test-case "names with NUL are refused"
  (parameterize ([current-credentials-backend (make-test-credentials-backend)])
    (check-exn exn:fail:contract? (lambda () (credential-set! "" "a" "x")))
    (check-exn exn:fail:contract? (lambda () (credential-set! "s" "a\0b" "x")))
    (check-exn exn:fail:contract? (lambda () (credential-set! "s" "a" "x\0y")))))
