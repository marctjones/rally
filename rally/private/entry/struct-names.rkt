#lang racket/base
;; The names of a struct's fields (layer 9; rally #594). A value does not know them; the module that defines its type does, so they are asked for
;; there, for whoever looks into a program that is being written (prompt.rkt).
;;
;;   (struct-field-names v namespaces)   v's fields in order, a parent's first, or #f. namespaces: those of the program's modules
(require (for-syntax racket/base racket/struct-info) "../base/contract.rkt" racket/string)
(provide (contract-out [struct-field-names (-> any/c (listof namespace?) (or/c #f (listof symbol?)))]))

;; '(point-x point-y), or #f for a name that is no struct's, or one whose accessors are not all known
(define-syntax (accessors-of stx)
  (syntax-case stx ()
    [(_ id)
     (let ([info (syntax-local-value #'id (lambda () #f))])
       (define names (and (struct-info? info) (list-ref (extract-struct-info info) 3)))
       (if (and names (andmap identifier? names))
           (with-syntax ([(name ...) (map syntax-e (reverse names))]) #'(quote (name ...)))
           #'(quote #f)))]))

(define here (variable-reference->module-source (#%variable-reference)))
(define (struct-field-names v namespaces)
  (define-values (type _more?) (struct-info v))
  (define types     ; the names of its type and of those above it
    (let up ([t type])
      (if t
          (let-values ([(name _i _a _ref _set _im super _s?) (struct-type-info t)]) (cons name (up super)))
          '())))
  (define count (sub1 (vector-length (struct->vector v))))
  (for/or ([ns (in-list (if (pair? types) namespaces '()))])
    (define accessors
      (with-handlers ([exn:fail? (lambda (_) #f)])
        (parameterize ([current-namespace ns])
          ;; so that the macro is there for eval; it brings no name
          (namespace-require (list 'only here))
          (define id (namespace-symbol->identifier (car types)))
          ;; the module may have another thing of that name
          (and (identifier-binding id) (eval #`(accessors-of #,id))))))
    (and accessors (= (length accessors) count) (map (lambda (a) (field-of a types)) accessors))))
(define (field-of accessor types)
  (define s (symbol->string accessor))
  (or (for/first ([t (in-list types)] #:when (string-prefix? s (format "~a-" t))) (string->symbol (substring s (add1 (string-length (symbol->string t))))))
      accessor))
