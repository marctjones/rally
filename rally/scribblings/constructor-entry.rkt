#lang racket/base
;; The manual's entries for constructors, made from the constructors themselves (rally #34): each keyword, its contract and
;; its default are read from the properties the procedure checks its arguments against, so an entry cannot say otherwise.
;;
;;   @constructor-entry[(rally/private/elements/button button) ([content (or/c string? element?)] ...) element?]{prose}
;;       a defproc: the keywords that are the constructor's own, then the positional arguments written here. A keyword
;;       that a positional argument sets, the type's content, is left out after #:content name.
;;   @constructor-keywords[(rally/private/mechanisms/layout column) #:common]     a table of the keywords every element takes
;;   @constructor-keywords[(rally/private/elements/button button) #:style]    and of those that are for its look
;;
;; The constructor is run for while the manual is compiled, and the manual is compiled again when its module changes.
(require (for-syntax racket/base racket/list racket/contract/base compiler/cm-accomplice syntax/modresolve)
         scribble/manual scribble/base)
(provide constructor-entry constructor-keywords)

(begin-for-syntax
  (define (get module name) (dynamic-require module name))
  (define (constructor-of module name)
    (define path (resolve-module-path module #f))
    (when (path? path) (register-external-module path))
    (get module name))
  (define constructor-module 'rally/private/tree/constructor)
  (define (property-of p field) ((get 'rally/private/tree/property (string->symbol (format "property-spec-~a" field))) p))
  (define (name-of p) (property-of p 'name))
  (define (style-names) (map name-of (get 'rally/private/paint-kit/base 'look-properties)))
  (define (common-names)
    (map name-of ((get 'rally/private/tree/element 'type-properties) (get 'rally/private/tree/element 'base-type))))
  (define (own-properties c)
    (define others (append (style-names) (common-names)))
    ;; what a control names itself is its own, whatever other elements call by that name
    (define its ((get constructor-module 'constructor-own-properties) c))
    (define control? (for/or ([p (in-list its)]) (memq (name-of p) (common-names))))
    (for/list ([p (in-list its)] #:unless (and (not control?) (memq (name-of p) others))) p))

  ;; a contract as the manual writes it
  (define (contract-datum p)
    (let loop ([d (contract-name (property-of p 'contract))])
      (cond [(eq? d 'natural?) 'exact-nonnegative-integer?]
            [(and (pair? d) (memq (car d) '(or/c and/c)))
             ;; an or/c in an or/c is one, and #:flat? and the like say nothing to a reader
             (cons (car d) (append-map (lambda (x) (let ([x (loop x)]) (if (and (pair? x) (eq? (car x) (car d))) (cdr x) (list x)))) (cdr d)))]
            [(and (pair? d) (eq? (car d) 'hash/c)) (map loop (take d 3))]
            [(list? d) (map loop d)]
            [else d])))
  ;; its default, as the code writes it
  (define (default-datum p) (property-of p 'default-source))
  ;; Scribble before Racket 9.3 subtracts from the span of an inexact number, to see whether #i was written, and fails without one
  (define (with-spans d)
    (cond [(pair? d) (cons (with-spans (car d)) (with-spans (cdr d)))]
          [(and (number? d) (inexact? d)) (datum->syntax #f d (vector #f #f #f #f 0))]
          [else d]))
  (define ((keyword-clause stx) p)
    (define name (name-of p))
    (datum->syntax stx (append (list (string->keyword (symbol->string name)) name (with-spans (contract-datum p)))
                               (if (property-of p 'required?) '() (list (with-spans (default-datum p))))))))

(define-syntax (constructor-entry stx)
  (syntax-case stx ()
    [(_ (module name) #:content content (argument ...) result body ...)
     (let* ([c (constructor-of (syntax->datum #'module) (syntax->datum #'name))]
            [skip (syntax->datum #'content)]
            [ps (filter (lambda (p) (not (memq (name-of p) skip))) (own-properties c))]
            [required (filter (lambda (p) (property-of p 'required?)) ps)])
       (for ([s (in-list skip)] #:unless (memq s (map name-of ((get constructor-module 'constructor-properties) c))))
         (raise-syntax-error #f (format "~a is not a keyword of ~a" s (syntax-e #'name)) stx #'content))
       (with-syntax ([(kw ...) (map (keyword-clause #'name) (append required (remq* required ps)))])
         #'(defproc (name kw ... argument ...) result body ...)))]
    [(_ (module name) (argument ...) result body ...)
     #'(constructor-entry (module name) #:content () (argument ...) result body ...)]))

(define-syntax (constructor-keywords stx)
  (syntax-case stx ()
    [(_ (module name) which)
     (let* ([c (constructor-of (syntax->datum #'module) (syntax->datum #'name))]
            [names (if (eq? (syntax-e #'which) '#:common) (common-names) (style-names))]
            [ps (filter (lambda (p) (memq (name-of p) names)) ((get constructor-module 'constructor-properties) c))])
       (with-syntax ([((kw contract default) ...)
                      (for/list ([p (in-list ps)])
                        (datum->syntax #'name (list (string->keyword (symbol->string (name-of p))) (with-spans (contract-datum p)) (with-spans (default-datum p)))))])
         #'(tabular #:sep (hspace 2) #:column-properties '(top top top)
                    (list (list (bold "Keyword") (bold "Contract") (bold "Default"))
                          (list (racket kw) (racket contract) (racket default)) ...))))]))
