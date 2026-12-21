#lang racket/base
;; Credentials on Windows: generic credentials in Credential Manager (CredWriteW, CredReadW,
;; CredDeleteW), kept for the user on this machine. The target name is "service:account", with
;; "\" and ":" in the service escaped by "\", so two credentials never share one; the account is
;; also the credential's user name. The secret is stored as UTF-16, as cmdkey and Credential
;; Manager's own dialogs write it.
(require (rename-in racket/contract/base [-> c->]) racket/string ffi/unsafe "../credentials.rkt" "utf16.rkt")
(provide (contract-out [windows-credentials-backend (c-> credentials-backend?)]
                       [credential-target (c-> string? string? string?)]))

(define advapi32 (and (eq? (system-type) 'windows) (ffi-lib "advapi32.dll")))

(define-cstruct _CREDENTIALW
  ([Flags _uint32] [Type _uint32] [TargetName _pointer] [Comment _pointer]
   [LastWrittenLow _uint32] [LastWrittenHigh _uint32]
   [CredentialBlobSize _uint32] [CredentialBlob _pointer] [Persist _uint32]
   [AttributeCount _uint32] [Attributes _pointer] [TargetAlias _pointer] [UserName _pointer]))

(define-syntax-rule (define-win name lib type)
  (define name (and lib (get-ffi-obj (symbol->string 'name) lib type (lambda () #f)))))
(define-win CredWriteW advapi32 (_fun #:abi 'stdcall #:save-errno 'windows _CREDENTIALW-pointer _uint32 -> _int))
(define-win CredReadW advapi32
  (_fun #:abi 'stdcall #:save-errno 'windows _string/utf-16 _uint32 _uint32 (out : (_ptr o _pointer)) -> (ok : _int) -> (and (not (zero? ok)) out)))
(define-win CredDeleteW advapi32 (_fun #:abi 'stdcall #:save-errno 'windows _string/utf-16 _uint32 _uint32 -> _int))
(define-win CredFree advapi32 (_fun #:abi 'stdcall _pointer -> _void))

(define CRED_TYPE_GENERIC 1)
(define CRED_PERSIST_LOCAL_MACHINE 2)
(define ERROR_NOT_FOUND 1168)

(define (credential-target service account)
  (string-append (string-replace (string-replace service "\\" "\\\\") ":" "\\:") ":" account))

(define (fail who what)
  (raise (exn:fail (format "~a: Credential Manager refused ~a (Windows error ~a)" who what (saved-errno))
                   (current-continuation-marks))))

(define (store! service account secret)
  (define blob (string->utf16le secret))
  (define target (utf16-pointer (credential-target service account)))
  (define user (utf16-pointer account))
  (define data (malloc (max 1 (bytes-length blob)) 'raw))
  (memcpy data blob (bytes-length blob))
  (define cred (make-CREDENTIALW 0 CRED_TYPE_GENERIC target #f 0 0 (bytes-length blob) data
                                 CRED_PERSIST_LOCAL_MACHINE 0 #f #f user))
  (define ok (CredWriteW cred 0))
  (memset data 0 (max 1 (bytes-length blob)))
  (free data) (free target) (free user)
  (when (zero? ok) (fail 'credential-set! "CredWriteW")))

(define (lookup service account)
  (define p (CredReadW (credential-target service account) CRED_TYPE_GENERIC 0))
  (cond
    [p
     (define cred (cast p _pointer _CREDENTIALW-pointer))
     (define n (CREDENTIALW-CredentialBlobSize cred))
     (define bs (make-bytes n))
     (memcpy bs (CREDENTIALW-CredentialBlob cred) n)
     (CredFree p)
     (utf16le->string bs)]
    [(= (saved-errno) ERROR_NOT_FOUND) #f]
    [else (fail 'credential-ref "CredReadW")]))

(define (remove! service account)
  (cond
    [(not (zero? (CredDeleteW (credential-target service account) CRED_TYPE_GENERIC 0))) #t]
    [(= (saved-errno) ERROR_NOT_FOUND) #f]
    [else (fail 'credential-remove! "CredDeleteW")]))

(define (windows-credentials-backend)
  (make-credentials-backend #:name 'windows #:set! store! #:ref lookup #:remove! remove!))

(module+ test
  (require rackunit)
  (check-equal? (credential-target "a:b" "c") "a\\:b:c")
  (check-equal? (credential-target "a" "b:c") "a:b:c")
  (check-not-equal? (credential-target "a:b" "c") (credential-target "a" "b:c")))
