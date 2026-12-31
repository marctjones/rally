#lang racket/base
;; Credentials on Linux and other Unix: the freedesktop.org Secret Service (GNOME Keyring, KWallet's
;; secret service, KeePassXC), through libsecret's synchronous password calls. Items carry the
;; schema "org.racket-lang.rally.Credential" with two string attributes, service and account, and
;; go to the default collection (the login keyring), which the desktop unlocks at login.
(require "system-library.rkt" ffi/unsafe "../credentials.rkt")
(provide unix-credentials-backend)

(define libsecret (system-library "libsecret-1" '("0" #f) #:fail (lambda () #f)))
(define glib (system-library "libglib-2.0" '("0" #f) #:fail (lambda () #f)))
(define-syntax-rule (define-c name lib type)
  (define name (and lib (get-ffi-obj (symbol->string 'name) lib type (lambda () #f)))))

;; The calls wait for a D-Bus reply (and perhaps an unlock prompt): blocking, so Racket's other OS
;; threads keep going; every pointer they take is raw memory.
(define-c secret_password_storev_sync libsecret
  (_fun #:blocking? #t _pointer _pointer _pointer _pointer _pointer _pointer _pointer -> _int))
(define-c secret_password_lookupv_sync libsecret
  (_fun #:blocking? #t _pointer _pointer _pointer _pointer -> _pointer))
(define-c secret_password_clearv_sync libsecret
  (_fun #:blocking? #t _pointer _pointer _pointer _pointer -> _int))
(define-c secret_password_free libsecret (_fun _pointer -> _void))
(define-c g_hash_table_new glib (_fun _fpointer _fpointer -> _pointer))
(define-c g_hash_table_insert glib (_fun _pointer _pointer _pointer -> _int))
(define-c g_hash_table_unref glib (_fun _pointer -> _void))
(define-c g_error_free glib (_fun _pointer -> _void))
(define g_str_hash (and glib (get-ffi-obj "g_str_hash" glib _fpointer (lambda () #f))))
(define g_str_equal (and glib (get-ffi-obj "g_str_equal" glib _fpointer (lambda () #f))))

;; A NUL-terminated UTF-8 copy in raw memory.
(define (c-string s)
  (define bs (string->bytes/utf-8 s))
  (define p (malloc (add1 (bytes-length bs)) 'raw))
  (memcpy p bs (bytes-length bs))
  (ptr-set! p _byte (bytes-length bs) 0)
  p)

;; SecretSchema on LP64: its name, flags, and 32 attributes of a name and a type, the unused ones NULL.
(define-abi-fact schema-size 592 #:c "sizeof(SecretSchema)")
(define-abi-fact first-attribute 16 #:c "offsetof(SecretSchema, attributes[0])")
(define-abi-fact second-attribute 32 #:c "offsetof(SecretSchema, attributes[1])")
(define-abi-fact message-offset 8 #:c "offsetof(GError, message)")
(define schema
  (and libsecret
       (let ([p (malloc schema-size 'raw)])
         (memset p 0 schema-size)
         (ptr-set! p _pointer (c-string "org.racket-lang.rally.Credential"))
         (ptr-set! p _pointer 'abs first-attribute (c-string "service"))   ; type 0 = SECRET_SCHEMA_ATTRIBUTE_STRING
         (ptr-set! p _pointer 'abs second-attribute (c-string "account"))
         p)))

(define (unavailable)
  (raise (exn:fail:unsupported "credentials: libsecret (libsecret-1.so.0) is not installed"
                               (current-continuation-marks))))

;; Runs (proc attributes error-box), with the attribute table and GError slot freed after; raises
;; the GError's message, if any.
(define (with-attributes who service account proc)
  (unless (and libsecret glib schema) (unavailable))
  (define strings (map c-string (list "service" service "account" account)))
  (define table (g_hash_table_new g_str_hash g_str_equal))
  (g_hash_table_insert table (list-ref strings 0) (list-ref strings 1))
  (g_hash_table_insert table (list-ref strings 2) (list-ref strings 3))
  (define err (malloc _pointer 'raw))
  (ptr-set! err _pointer #f)
  (dynamic-wind
   void
   (lambda ()
     (define result (proc table err))
     (define e (ptr-ref err _pointer))
     (when e
       (define msg (bytes->string/utf-8 (cast (ptr-ref e _pointer 'abs message-offset) _pointer _bytes) #\?))
       (g_error_free e)
       (raise (exn:fail (format "~a: the Secret Service refused: ~a" who msg) (current-continuation-marks))))
     result)
   (lambda ()
     (g_hash_table_unref table)
     (for-each free strings)
     (free err))))

(define (store! service account secret)
  (define label (c-string (format "~a (~a)" service account)))
  (define pw (c-string secret))
  (dynamic-wind
   void
   (lambda ()
     (with-attributes 'credential-set! service account
       (lambda (attrs err) (secret_password_storev_sync schema attrs #f label pw #f err))))
   (lambda ()
     ;; wipe the copy of the secret before giving the memory back
     (memset pw 0 (add1 (bytes-length (string->bytes/utf-8 secret))))
     (free pw) (free label))))

(define (lookup service account)
  (define p (with-attributes 'credential-ref service account
              (lambda (attrs err) (secret_password_lookupv_sync schema attrs #f err))))
  (and p (begin0 (bytes->string/utf-8 (cast p _pointer _bytes) #\?)
                 (secret_password_free p))))

(define (clear! service account)
  (not (zero? (with-attributes 'credential-remove! service account
                (lambda (attrs err) (secret_password_clearv_sync schema attrs #f err))))))

(define (unix-credentials-backend)
  (make-credentials-backend #:name 'unix #:set! store! #:ref lookup #:remove! clear!))
