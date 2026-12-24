#lang racket/base
;; Credentials (rally #50): secrets such as an assistant's API key, kept in the system's own store
;; (the Keychain on macOS, Credential Manager on Windows, the Secret Service through libsecret on
;; Linux), never in a file of the program's. A secret is found by a service name and an account.
;;
;; One interface, a backend per OS (private/credentials-*.rkt) chosen once on first use, and a test
;; backend that keeps secrets in memory.
(require racket/contract/base racket/lazy-require "private/os.rkt")

(provide
 (contract-out
  [credential-name? (-> any/c boolean?)]
  [account? (-> any/c boolean?)]
  [secret? (-> any/c boolean?)]
  [credential-set! (-> credential-name? account? secret? void?)]
  [credential-ref (-> credential-name? account? (or/c #f secret?))]
  [credential-remove! (-> credential-name? account? boolean?)]
  [credentials-backend? (-> any/c boolean?)]
  [make-credentials-backend
   (-> #:name symbol?
       #:set! (-> credential-name? account? secret? any)
       #:ref (-> credential-name? account? (or/c #f secret?))
       #:remove! (-> credential-name? account? any/c)
       credentials-backend?)]
  [credentials-backend-name (-> credentials-backend? symbol?)]
  [current-credentials-backend (parameter/c (or/c #f credentials-backend?))]
  [system-credentials-backend (-> credentials-backend?)]
  [make-test-credentials-backend (-> credentials-backend?)]))

(lazy-require ["private/credentials-macos.rkt" (macos-credentials-backend)]
              ["private/credentials-windows.rkt" (windows-credentials-backend)]
              ["private/credentials-unix.rkt" (unix-credentials-backend)])

(define (no-nul? s) (not (for/or ([c (in-string s)]) (char=? c #\nul))))

;; A service name: not empty, no NUL (every store keeps it as a C string).
(define (credential-name? v) (and (string? v) (positive? (string-length v)) (no-nul? v)))
;; An account: any string with no NUL, the empty one included.
(define (account? v) (and (string? v) (no-nul? v)))
;; A secret: a string with no NUL. It is stored as UTF-8 (UTF-16 on Windows).
(define (secret? v) (and (string? v) (no-nul? v)))

(struct credentials-backend (name set! ref remove!))
(define (make-credentials-backend #:name name #:set! set #:ref ref #:remove! remove)
  (credentials-backend name set ref remove))

(define system-backend #f)
(define (system-credentials-backend)
  (unless system-backend
    (set! system-backend
          (case (platform-os)
            [(macos) (macos-credentials-backend)]
            [(windows) (windows-credentials-backend)]
            [else (unix-credentials-backend)])))
  system-backend)

(define current-credentials-backend (make-parameter #f))
(define (backend) (or (current-credentials-backend) (system-credentials-backend)))

;; Stores secret for service and account, replacing one stored before.
(define (credential-set! service account secret)
  ((credentials-backend-set! (backend)) service account secret)
  (void))

;; The secret stored for service and account, or #f.
(define (credential-ref service account)
  ((credentials-backend-ref (backend)) service account))

;; Removes it; #t if there was one.
(define (credential-remove! service account)
  (and ((credentials-backend-remove! (backend)) service account) #t))

(define (make-test-credentials-backend)
  (define store (make-hash))
  (make-credentials-backend
   #:name 'test
   #:set! (lambda (s a v) (hash-set! store (cons s a) v))
   #:ref (lambda (s a) (hash-ref store (cons s a) #f))
   #:remove! (lambda (s a) (begin0 (hash-has-key? store (cons s a)) (hash-remove! store (cons s a))))))

(module+ test
  (require rackunit)
  (parameterize ([current-credentials-backend (make-test-credentials-backend)])
    (check-false (credential-ref "svc" "me"))
    (credential-set! "svc" "me" "k1")
    (credential-set! "svc" "me" "k2")
    (check-equal? (credential-ref "svc" "me") "k2")
    (check-true (credential-remove! "svc" "me"))
    (check-false (credential-remove! "svc" "me"))))
