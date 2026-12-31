#lang racket/base
;; COM objects that Racket makes, and plain calls to others (layer 3, Windows only; rally #311).
;;
;;   (com-class iid method ...)        what an object of one interface does, besides IUnknown's three. method: a procedure
;;                                     (state argument ...), foreign-callback's type for it as com-type makes one, in pairs. Before
;;                                     each may stand its name in the headers, 'IDropTarget::Drop, by which it is checked against them
;;   (com-type argument-type ...)      the type of a method that answers an HRESULT
;;   (com-make class state)            an object with one reference, the maker's. Its methods get state first. Windows gives
;;                                     back its own references; the memory goes with the last one
;;   (com-create clsid iid)            an object of Windows', in this process; or #f
;;   (com-call index name type ...)    a procedure (object argument ... -> HRESULT). name: as 'IDataObject::GetData; it may be left out
;;   (com-keep! object)                one reference more. com.rkt's com-release! is for OS threads; (com-give-back! object) here
;;
;; All of it is for the thread that has the windows. These calls are not #:blocking?, as com.rkt's are: while one is answered,
;; Windows may call methods and window procedures of ours. So what they are given must not move ('atomic-interior or 'raw).
(require (rename-in racket/contract/base [-> c:->]) racket/list ffi/unsafe "ffi.rkt" (only-in "com.rkt" guid) "../native/callback.rkt")
(provide (contract-out [com-class (->* (cpointer?) #:rest (listof (or/c symbol? procedure? callback-type?)) com-class?)]
                       [com-type (->* () #:rest (listof ctype?) callback-type?)]
                       [com-make (c:-> com-class? any/c cpointer?)]
                       [com-create (c:-> cpointer? cpointer? (or/c #f cpointer?))]
                       [com-call (->* (exact-nonnegative-integer?) #:rest (listof (or/c symbol? ctype?)) procedure?)]
                       [com-keep! (c:-> cpointer? any)]
                       [com-give-back! (c:-> cpointer? any)]))

(define S_OK 0)
(define E_NOINTERFACE (- #x80004002 #x100000000))
(define E_UNEXPECTED (- #x8000FFFF #x100000000))   ; what a method answers that raised

;; ---- calls ---------------------------------------------------------------------------------------------

(define-ole32 CoCreateInstance (_wfun _pointer _pointer _DWORD _pointer (object : (_ptr o _pointer atomic-interior)) -> (result : _HRESULT)
                                      -> (and (not (negative? result)) object)))
(define CLSCTX_INPROC_SERVER 1)
(define (com-create clsid iid) (CoCreateInstance clsid #f CLSCTX_INPROC_SERVER iid))
(define (com-call index . name+types)
  (define type (_cprocedure (cons _pointer (filter ctype? name+types)) _HRESULT))
  (lambda (object . arguments) (apply (ptr-ref (ptr-ref object _pointer) type index) object arguments)))
(define com-keep! (com-call 1))
(define com-give-back! (com-call 2))

;; ---- objects -------------------------------------------------------------------------------------------

;; table: the addresses of its methods; callbacks: the same as foreign-callback made them, held for as long as the class
(struct com-class (table callbacks) #:constructor-name new-class #:omit-define-syntaxes)
(struct object (state [references #:mutable]))
(define objects (make-hasheqv))   ; address -> object

(define (com-type . types) (callback-type (_cprocedure (list* _intptr types) _HRESULT #:atomic? #t) E_UNEXPECTED))
(define count-type (callback-type (_cprocedure (list _intptr) _ULONG #:atomic? #t) 0))

(define IID_IUnknown (guid "00000000-0000-0000-C000-000000000046"))
(define (guid-bytes p) (define bs (make-bytes 16)) (memcpy bs p 16) bs)

(define (keep address)
  (define o (hash-ref objects address))
  (set-object-references! o (add1 (object-references o)))
  (object-references o))
(define (give-back address)
  (define o (hash-ref objects address))
  (define left (sub1 (object-references o)))
  (set-object-references! o left)
  (when (zero? left)
    (hash-remove! objects address)
    (free (cast address _intptr _pointer)))
  left)

(define (com-class iid . methods)
  (define known (map guid-bytes (list IID_IUnknown iid)))
  (define (query address wanted out)
    (define known? (member (guid-bytes wanted) known))
    (ptr-set! out _intptr (if known? address 0))
    (cond [known? (keep address) S_OK] [else E_NOINTERFACE]))
  (define own
    (let loop ([methods (filter-not symbol? methods)])
      (if (null? methods) '()
          (let ([method (first methods)])
            (cons (foreign-callback (lambda (address . arguments) (apply method (object-state (hash-ref objects address)) arguments))
                                    (second methods))
                  (loop (cddr methods)))))))
  (define callbacks
    (list* (foreign-callback query (com-type _pointer _pointer)) (foreign-callback keep count-type)
           (foreign-callback give-back count-type) own))
  (define table (malloc 'raw (* (ctype-sizeof _pointer) (length callbacks))))
  (for ([c (in-list callbacks)] [i (in-naturals)]) (ptr-set! table _fpointer i c))
  (new-class table callbacks))

;; An object is the address of its class's table.
(define (com-make class state)
  (define p (malloc 'raw (ctype-sizeof _pointer)))
  (ptr-set! p _pointer (com-class-table class))
  (hash-set! objects (cast p _pointer _intptr) (object state 1))
  p)
