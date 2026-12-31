#lang racket/base
;; Calls to the methods of a COM object (layer 3), fit for an OS thread that is no Racket thread
;; (dialogs.rkt): ffi/unsafe/com keeps its objects with custodians and finalizers, which need one.
;;
;;   (com-method index name arg-type ...)   name: the header's, as 'IFileOpenDialog::Show, by which the call is checked against it
;;       (rally-tools/foreign-check.rkt); it may be left out. Gives a procedure (object arg ... -> HRESULT) that calls the method at
;;       index in the object's table, 0 being QueryInterface. The call is #:blocking?, as it may show a
;;       dialog or ask the network: every pointer given must be to memory that does not move ('raw)
;;   (com-release! object)             gives the object back
;;   (guid "D57C7288-...")             the GUID in raw memory, kept for the process
(require "../../../platform/private/system-library.rkt" (rename-in racket/contract/base [-> c:->]) ffi/unsafe)
(provide (contract-out [com-method (->* (exact-nonnegative-integer?) #:rest (listof (or/c symbol? ctype?)) procedure?)]
                       [com-release! procedure?]   ; flat, as com-method's result: a wrapper would run on the OS thread
                       [guid (c:-> #px"^[[:xdigit:]]{8}(-[[:xdigit:]]{4}){3}-[[:xdigit:]]{12}$" cpointer?)]))

;; Racket makes the code for a type of call when an address first gets that type. That must happen here, on
;; Racket's thread, so any address gets it now; the OS thread then only wraps the real one.
(define any-address (malloc _byte 'raw))
(define (com-method index . name+types)
  (define type (_cprocedure (cons _pointer (filter ctype? name+types)) _int32 #:blocking? #t))
  (void (cast any-address _pointer type))
  (lambda (object . args)
    (apply (ptr-ref (ptr-ref object _pointer) type index) object args)))
(define com-release! (com-method 2))

(define (guid s)
  (define digits (regexp-replace* #rx"-" s ""))
  (define (number from to) (string->number (substring digits from to) 16))
  (define bs
    (bytes-append (integer->integer-bytes (number 0 8) 4 #f #f) (integer->integer-bytes (number 8 12) 2 #f #f) (integer->integer-bytes (number 12 16) 2 #f #f)
                  (apply bytes (for/list ([i (in-range 16 32 2)]) (number i (+ i 2))))))
  (define p (malloc (bytes-length bs) 'raw))
  (memcpy p bs (bytes-length bs))
  p)

(module+ test
  (require rackunit ffi/unsafe/os-thread)
  (define (raw-pointer v) (define p (malloc 8 'raw)) (ptr-set! p _pointer v) p)
  ;; an object whose methods are C's memcmp, at index 3: "this" is the first of the two compared
  (define table (malloc 32 'raw))
  (ptr-set! table _fpointer 3 (get-ffi-obj "memcmp" (if (eq? (system-type 'os) 'windows) (system-library "msvcrt") #f) _fpointer))
  (define object (raw-pointer table))
  (define same-object (raw-pointer table))
  (define compare (com-method 3 _pointer _size))
  (test-case "a method is called with the object first"
    (check-equal? (compare object same-object 8) 0)
    (check-not-equal? (compare object table 8) 0))
  (test-case "from an OS thread, while Racket's own threads allocate and collect"
    (when (os-thread-enabled?)
      (define done (make-os-semaphore))
      (define wrong 0) (define finished? #f)
      (call-in-os-thread
       (lambda ()
         (for ([_ (in-range 100000)]) (unless (eqv? 0 (compare object same-object 8)) (set! wrong (add1 wrong))))
         (set! finished? #t)
         (os-semaphore-post done)))
      (let loop () (unless finished? (collect-garbage 'minor) (sleep 0) (loop)))
      (os-semaphore-wait done)
      (check-equal? wrong 0)))
  (test-case "a GUID's first three parts are numbers, its last eight bytes are in order"
    (define g (guid "00112233-4455-6677-8899-AABBCCDDEEFF"))
    (check-equal? (list (ptr-ref g _uint32 0) (ptr-ref g _uint16 2) (ptr-ref g _uint16 3)
                        (for/list ([i 8]) (ptr-ref g _uint8 (+ 8 i))))
                  '(#x00112233 #x4455 #x6677 (#x88 #x99 #xAA #xBB #xCC #xDD #xEE #xFF)))
    (free g)))
