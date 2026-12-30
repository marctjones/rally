#lang racket/base
;; What each stable name takes (rally #699): its arguments, its contract, and the options that the promise covers. rally-tools/surface.rktd
;; says which names those are, and docs/DESIGN.md 13.2 what is promised.
;;
;;   racket rally-tools/stable.rkt record    writes rally-tests/stable-names.rktd, which rally-tests/rally-stable-names-test.rkt compares with
;;
;; Record again only when a name accepts more than before, or came to the stable names. Anything else breaks the promise.
(require racket/contract/base racket/list racket/match racket/pretty "surface.rkt"
         (only-in "../rally/private/tree/constructor.rkt" constructor? constructor-properties)
         (only-in "../rally/private/tree/property.rkt" property-spec-name property-spec-contract property-spec-default-source property-spec-required?))
(provide (contract-out
          [stable-signatures (-> (listof (cons/c symbol? list?)))]
          [recorded-signatures (-> (listof (cons/c symbol? list?)))]
          [record-file path?]))

(define record-file (build-path rally-root "rally-tests" "stable-names.rktd"))
(define (recorded-signatures) (call-with-input-file record-file read))

;; A check without a name is called by its place in the source, which moves with every edit above it and is written otherwise on Windows
(define (written v) (regexp-replace* #px"[^\\s()\"]*[.]rkt:\\d+:\\d+" (format "~s" v) "a-check"))
(define (keyword->name k) (string->symbol (keyword->string k)))

;; An element's constructor: each promised option with its contract and its default
(define (constructor-signature name v options)
  (define specs (for/hasheq ([p (in-list (constructor-properties v))]) (values (property-spec-name p) p)))
  (list* 'element
         `(arguments ,(written (procedure-arity v)))
         (for/list ([o (in-list options)] #:unless (eq? o 'key))   ; each has #:key, which is no property
           (define p (hash-ref specs o (lambda () (error 'stable "~a has no option ~a, which is promised" name o))))
           (list o (written (contract-name (property-spec-contract p)))
                 (if (property-spec-required? p) 'required (written (property-spec-default-source p)))))))

;; Any other procedure: its contract speaks of every option, so of an option that isn't promised too. A change there shows here and may be recorded.
(define (procedure-signature name v options)
  (define-values (required accepted) (procedure-keywords v))
  (for ([o (in-list options)] #:unless (memq o (map keyword->name (or accepted '()))))
    (error 'stable "~a has no option ~a, which is promised" name o))
  (define contract (value-contract v))
  `(procedure (arguments ,(written (procedure-arity v)))
              (required ,@(map keyword->name required))
              (options ,@options)
              (contract ,(and contract (written (contract-name contract))))))

(define (stable-signatures)
  (define t (read-table))
  (define of-every-element (stable-options t))
  (for/list ([p (in-list (stable-names t))])
    (match-define (promise _area facade name options) p)
    ;; a name with a contract is a form that gives its value, and another form gives none
    (define v (with-handlers ([exn:fail:syntax? (lambda (_) #f)])
                (dynamic-require (build-path rally-root (facade-file t facade)) name)))
    (list* name facade
           (cond [(not v) '(syntax)]
                 [(constructor? v) (constructor-signature name v (append options of-every-element))]
                 [(procedure? v) (procedure-signature name v options)]
                 [else '(value)]))))

(module+ main
  (match (current-command-line-arguments)
    [(vector "record")
     (call-with-output-file record-file #:exists 'truncate
       (lambda (out)
         (write-string ";; Written by `racket rally-tools/stable.rkt record`: what each stable name takes. See that file.\n" out)
         (pretty-write (stable-signatures) out)))]
    [_ (eprintf "usage: racket rally-tools/stable.rkt record\n") (exit 2)]))
