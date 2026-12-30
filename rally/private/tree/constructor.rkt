#lang racket/base
;; Constructors (layer 2; docs/DESIGN.md §4): the procedure that makes an element, or a control, by keywords. It takes
;; exactly the keywords of its properties, and #:key, and Racket refuses any other where it is called.
;;
;; A constructor carries its contract, made from those properties, so (value-contract button) says what `button` takes and
;; the manual's entries are made from the same properties (rally/scribblings/constructor-entry.rkt): neither can drift from
;; the code (rally #34). The contract is not wrapped around it: a constructor checks each value itself, against the same
;; property contracts and blaming its caller, and one that a program makes with define-element does so with no
;; contract-out.
(require "../base/contract.rkt" racket/contract/combinator racket/list "../base/site.rkt" "property.rkt" "signal.rkt" (submod "signal.rkt" language))
(provide
 (contract-out
  [make-constructor (->* (symbol? procedure? (listof property-spec?)) (#:own (listof property-spec?) #:result flat-contract? #:rest (or/c flat-contract? (listof flat-contract?)))
                         constructor?)]
  [constructor? (-> any/c boolean?)]
  [constructor-properties (-> constructor? (listof property-spec?))]
  [constructor-own-properties (-> constructor? (listof property-spec?))]
  [property-keyword (-> property-spec? keyword?)])
 refuse-argument  ; as raise-argument-error, and says where who was called
 check-argument)   ; for every keyword of every element made: (check-argument who property value)

;; properties: all it takes, by name; own: those a reader is told of with it, the others being common to many
(struct constructor (procedure name properties own contract)
  #:property prop:procedure 0
  #:property prop:object-name 1
  #:property prop:contracted 4)
(define (constructor-own-properties c) (constructor-own c))

;; proc: a make-keyword-procedure's, which takes any keywords. rest: a contract on the list of its positional arguments,
;; or, when it takes a fixed number, a list of one for each.
(define (make-constructor name proc specs #:own [own specs] #:result [result any/c] #:rest [rest (listof any/c)])
  (define (sorted ps) (sort ps symbol<? #:key property-spec-name))
  (define required (map property-keyword (filter property-spec-required? specs)))
  ;; What making an element reads, as the value of a signal that it checks, is no dependency of what is being computed around it: a computed
  ;; signal that gives an element would make another one with each change of what the first one follows by itself (#683)
  (define made
    (make-keyword-procedure (lambda (ks vs . args) (if (being-read?) (without-reading (lambda () (keyword-apply proc ks vs args))) (keyword-apply proc ks vs args)))
                            (lambda args (if (being-read?) (without-reading (lambda () (apply proc args))) (apply proc args)))))
  (constructor (procedure-rename
                (procedure-reduce-keyword-arity made (procedure-arity proc) (sort required keyword<?)
                                                (sort (cons '#:key (map property-keyword specs)) keyword<?))
                name)
               name (sorted specs) (sorted own) (contract-of (sorted specs) result rest)))
(define (property-keyword p) (string->keyword (symbol->string (property-spec-name p))))

;; Each keyword takes what its property does, or a signal of it.
(define (contract-of specs result rest)
  (define-values (required optional) (partition property-spec-required? specs))
  (define (accepts p) (or/c signal? (property-spec-contract p)))
  (define all (sort (cons (cons '#:key any/c) (for/list ([p (in-list optional)]) (cons (property-keyword p) (accepts p))))
                    keyword<? #:key car))
  (dynamic->* #:mandatory-domain-contracts (if (list? rest) rest '())
              #:mandatory-keywords (map property-keyword required) #:mandatory-keyword-contracts (map accepts required)
              #:optional-keywords (map car all) #:optional-keyword-contracts (map cdr all)
              #:rest-contract (if (list? rest) #f rest) #:range-contracts (list result)))

;; v, or a signal's current value, meets p's contract, or who's caller is blamed.
(define (check-argument who p v)
  (define v* (if (signal? v) (signal-ref v) v))
  (unless (property-accepts? p v*)
    (refuse-argument who (format "~a for #:~a" (contract-name (property-spec-contract p)) (property-spec-name p)) v*)))
(define (refuse-argument who expected v) (placed (raise-argument-error who expected v)))
