#lang racket/base
;; What an element style may name besides what every element has: a type's parts, its states and its properties (layer 0,
;; for syntax alone; docs/DESIGN.md §6, rally #357). define-element's #:style-names and style.rkt's define-style-names bind
;; one to name-style-names, where element-style finds it while a module compiles.
;;
;;   (define-declaration name clauses stx)   the definition of name's; clauses: (#:from other #:parts (part ...)
;;                                           #:states (state ...) #:properties (property ...)), each optional
;;   (declaration-of name stx)               name's, or a syntax error at name
(require racket/list racket/syntax syntax/parse (for-template racket/base))
(provide (struct-out style-declaration) no-declaration define-declaration declaration-of)

(struct style-declaration (parts states properties))
(define no-declaration (style-declaration '() '() '()))

(define (declaration-id name) (format-id name "~a-style-names" name))

(define (declaration-of name stx)
  (define id (declaration-id name))
  (define found (syntax-local-value id (lambda () #f)))
  (unless (style-declaration? found)
    (raise-syntax-error #f (format "~a is not defined here: ~a declares no names for styles, or its module does not provide them"
                                   (syntax-e id) (syntax-e name))
                        stx name))
  found)

(define (define-declaration name clauses stx)
  (syntax-parse clauses
    #:context stx
    [((~alt (~optional (~seq #:from from:id))
            (~optional (~seq #:parts (part:id ...)))
            (~optional (~seq #:states (state:id ...)))
            (~optional (~seq #:properties (property:id ...))))
      ...)
     (define base (if (attribute from) (declaration-of #'from stx) no-declaration))
     (define (with ids inherited) (remove-duplicates (append inherited (map syntax-e (or ids '())))))
     (with-syntax ([id (declaration-id name)]
                   [parts (with (attribute part) (style-declaration-parts base))]
                   [states (with (attribute state) (style-declaration-states base))]
                   [properties (with (attribute property) (style-declaration-properties base))])
       #'(define-syntax id (style-declaration 'parts 'states 'properties)))]))
