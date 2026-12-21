#lang racket/base
;; The credentials service against the system's store: the Keychain on macOS, Credential Manager on
;; Windows, the Secret Service on Linux (CI runs it under dbus-run-session with gnome-keyring
;; unlocked). Each run uses a service name of its own and removes what it stored.
(require rackunit rally/platform/credentials)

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
  (round-trip))

(test-case "the test backend behaves the same and touches no store"
  (parameterize ([current-credentials-backend (make-test-credentials-backend)])
    (round-trip)))

(test-case "names with NUL are refused"
  (parameterize ([current-credentials-backend (make-test-credentials-backend)])
    (check-exn exn:fail:contract? (lambda () (credential-set! "" "a" "x")))
    (check-exn exn:fail:contract? (lambda () (credential-set! "s" "a\0b" "x")))
    (check-exn exn:fail:contract? (lambda () (credential-set! "s" "a" "x\0y")))))
