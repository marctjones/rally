#lang racket/base
;; Credentials on macOS: generic-password items in the user's default keychain (the login keychain),
;; or in another one that is named, through the Security framework's SecItem calls. An item's service and account are the
;; credential's; its label is "service (account)", which Keychain Access shows.
(require ffi/unsafe "../credentials.rkt")
(provide macos-credentials-backend)

(define security (ffi-lib "/System/Library/Frameworks/Security.framework/Security" #:fail (lambda () #f)))
(define cf (ffi-lib "/System/Library/Frameworks/CoreFoundation.framework/CoreFoundation" #:fail (lambda () #f)))
(define-syntax-rule (define-c name lib type)
  (define name (and lib (get-ffi-obj (symbol->string 'name) lib type (lambda () #f)))))
;; a CFStringRef or CFBooleanRef constant: the value of the global
(define (constant lib name) (and lib (get-ffi-obj name lib _pointer (lambda () #f))))
;; a struct constant such as kCFTypeDictionaryKeyCallBacks: its address
(define (address lib name) (and lib (ffi-obj-ref name lib (lambda () #f))))

(define-c CFStringCreateWithBytes cf (_fun _pointer _bytes _long _uint32 _stdbool -> _pointer))
(define-c CFDataCreate cf (_fun _pointer _bytes _long -> _pointer))
(define-c CFDataGetLength cf (_fun _pointer -> _long))
(define-c CFDataGetBytePtr cf (_fun _pointer -> _pointer))
(define-c CFDictionaryCreate cf (_fun _pointer _pointer _pointer _long _pointer _pointer -> _pointer))
(define-c CFStringGetCString cf (_fun _pointer _bytes _long _uint32 -> _stdbool))
(define-c CFRelease cf (_fun _pointer -> _void))
(define-c CFArrayCreate cf (_fun _pointer (_list i _pointer) _long _pointer -> _pointer))
(define-c SecKeychainOpen security (_fun _path (out : (_ptr o _pointer)) -> (st : _int32) -> (values st out)))
(define-c SecItemAdd security (_fun _pointer _pointer -> _int32))
(define-c SecItemUpdate security (_fun _pointer _pointer -> _int32))
(define-c SecItemDelete security (_fun _pointer -> _int32))
(define-c SecItemCopyMatching security (_fun _pointer (out : (_ptr o _pointer)) -> (st : _int32) -> (values st out)))
(define-c SecCopyErrorMessageString security (_fun _int32 _pointer -> _pointer))

(define kCFStringEncodingUTF8 #x08000100)
(define errSecSuccess 0)
(define errSecItemNotFound -25300)

(define-values (kSecClass kSecClassGenericPassword kSecAttrService kSecAttrAccount kSecAttrLabel
                kSecValueData kSecReturnData kSecMatchLimit kSecMatchLimitOne kSecUseKeychain kSecMatchSearchList kCFBooleanTrue)
  (apply values (append (for/list ([n '("kSecClass" "kSecClassGenericPassword" "kSecAttrService"
                                        "kSecAttrAccount" "kSecAttrLabel" "kSecValueData"
                                        "kSecReturnData" "kSecMatchLimit" "kSecMatchLimitOne"
                                        "kSecUseKeychain" "kSecMatchSearchList")])
                          (constant security n))
                        (list (constant cf "kCFBooleanTrue")))))
(define key-callbacks (address cf "kCFTypeDictionaryKeyCallBacks"))
(define array-callbacks (address cf "kCFTypeArrayCallBacks"))
(define value-callbacks (address cf "kCFTypeDictionaryValueCallBacks"))

(define (cf-string s)
  (define bs (string->bytes/utf-8 s))
  (CFStringCreateWithBytes #f bs (bytes-length bs) kCFStringEncodingUTF8 #f))

;; Calls (proc dict) with a CFDictionary of the pairs; the CF objects made here are released after.
;; A pair's value is a Racket string (made a CFString), bytes (a CFData) or a CF pointer.
(define (call-with-dictionary pairs proc)
  (define made '())
  (define (cf-value v)
    (cond
      [(string? v) (let ([s (cf-string v)]) (set! made (cons s made)) s)]
      [(bytes? v) (let ([d (CFDataCreate #f v (bytes-length v))]) (set! made (cons d made)) d)]
      [else v]))
  (define n (length pairs))
  (define keys (malloc (max 1 n) _pointer 'raw))
  (define vals (malloc (max 1 n) _pointer 'raw))
  (for ([p (in-list pairs)] [i (in-naturals)])
    (ptr-set! keys _pointer i (car p))
    (ptr-set! vals _pointer i (cf-value (cdr p))))
  (define dict (CFDictionaryCreate #f keys vals n key-callbacks value-callbacks))
  (dynamic-wind
   void
   (lambda () (proc dict))
   (lambda ()
     (CFRelease dict)
     (for-each CFRelease made)
     (free keys) (free vals))))

(define (check who st)
  (unless (= st errSecSuccess)
    (define m (SecCopyErrorMessageString st #f))
    (define msg (if m
                    (let ([buf (make-bytes 512 0)])
                      (CFStringGetCString m buf 512 kCFStringEncodingUTF8)
                      (CFRelease m)
                      (bytes->string/utf-8 (car (regexp-match #rx#"^[^\0]*" buf)) #\?))
                    "unknown error"))
    (raise (exn:fail (format "~a: the Keychain refused: ~a (OSStatus ~a)" who msg st)
                     (current-continuation-marks)))))

(define (item service account)
  (unless (and security cf)
    (raise (exn:fail:unsupported "credentials: the Security framework is not available"
                                 (current-continuation-marks))))
  (list (cons kSecClass kSecClassGenericPassword)
        (cons kSecAttrService service)
        (cons kSecAttrAccount account)))

;; keychain: the file of the one to use, or #f for the default one; for a test, which is to leave the person's alone (#114). It is
;; opened with the first credential, and stays so.
(define (macos-credentials-backend #:keychain [keychain #f])
  (define opened #f)
  (define (the-keychain)
    (unless opened
      (define-values (st ref) (SecKeychainOpen keychain))
      (check 'credentials st)
      (set! opened (cons ref (CFArrayCreate #f (list ref) 1 array-callbacks))))
    opened)
  (define (to) (if keychain (list (cons kSecUseKeychain (car (the-keychain)))) '()))                ; where a new one goes
  (define (sought service account)
    (append (item service account) (if keychain (list (cons kSecMatchSearchList (cdr (the-keychain)))) '())))

  (define (store! service account secret)
    (define data (string->bytes/utf-8 secret))
    (define st
      (call-with-dictionary (sought service account)
        (lambda (query)
          (call-with-dictionary (list (cons kSecValueData data))
            (lambda (changes) (SecItemUpdate query changes))))))
    (cond
      [(= st errSecItemNotFound)
       (check 'credential-set!
              (call-with-dictionary (append (item service account) (to)
                                            (list (cons kSecAttrLabel (format "~a (~a)" service account))
                                                  (cons kSecValueData data)))
                (lambda (attrs) (SecItemAdd attrs #f))))]
      [else (check 'credential-set! st)]))

  (define (lookup service account)
    (call-with-dictionary (append (sought service account)
                                  (list (cons kSecReturnData kCFBooleanTrue)
                                        (cons kSecMatchLimit kSecMatchLimitOne)))
      (lambda (query)
        (define-values (st data) (SecItemCopyMatching query))
        (cond
          [(= st errSecItemNotFound) #f]
          [else
           (check 'credential-ref st)
           (define n (CFDataGetLength data))
           (define bs (make-bytes n))
           (memcpy bs (CFDataGetBytePtr data) n)
           (CFRelease data)
           (bytes->string/utf-8 bs #\?)]))))

  (define (remove! service account)
    (define st (call-with-dictionary (sought service account) SecItemDelete))
    (cond
      [(= st errSecItemNotFound) #f]
      [else (check 'credential-remove! st) #t]))

  (make-credentials-backend #:name 'macos #:set! store! #:ref lookup #:remove! remove!))
