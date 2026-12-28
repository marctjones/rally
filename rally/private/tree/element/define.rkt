#lang racket/base
;; define-element and define-constructor: a type with its constructor, which takes the type's properties by keyword and its children.
(require racket/contract/base racket/list (for-syntax racket/base racket/list racket/syntax "../../drawing/style-declaration.rkt" "../../base/option-names.rkt") "../property.rkt" "../signal.rkt" "../constructor.rkt"
         "type.rkt" "node.rkt" "base.rkt" "writing.rkt" "children.rkt")
(provide define-element define-constructor element-constructor-of element-maker)

(begin-for-syntax
  ;; define-element's options -> what follows #:style-names, or #f, and the other options
  (define (split-style-names options)
    (define after (memf (lambda (o) (eq? (syntax-e o) '#:style-names)) options))
    (cond [(and after (pair? (cdr after)))
           (define before (for/list ([o (in-list options)] #:break (eq? o (car after))) o))
           (list* (cadr after) (append before (cddr after)))]
          [else (cons #f options)]))
  ;; The names of all the properties of a type with these options, or #f.
  (define (type-option-names options)
    (define after (memf (lambda (o) (eq? (syntax-e o) '#:properties)) options))
    (define own (if (and after (pair? (cdr after))) (option-names (cadr after)) '()))
    (and own (remove-duplicates (append own (known-names #'base-properties))))))
;; Where its #:properties show their names, the constructor and the type are bound to what knows them: an option the type does
;; not have is then an error while the caller's module compiles, and a control made of the type knows what it takes (rally #346).
(define-syntax (define-element stx)
  (syntax-case stx ()
    [(_ name given ...)
     (with-syntax* ([cls (format-id #'name "~a-type" #'name)]
                    [pred (format-id #'name "~a?" #'name)]
                    [(names opt ...) (split-style-names (syntax->list #'(given ...)))]
                    [(declaration ...) (if (syntax-e #'names) (list (define-declaration #'name #'names stx)) '())]
                    [options (type-option-names (syntax->list #'(opt ...)))]
                    [(binding ...)
                     (if (syntax-e #'options)
                         #'((define-syntax cls (known-options #'the-type 'options))
                            (define-syntax name (known-constructor #'the-constructor 'options)))
                         #'((define cls the-type) (define name the-constructor)))])
       #'(begin
           declaration ...
           (define the-type
             (register-element-type!
              (make-element-type 'name #:source (variable-reference->module-source (#%variable-reference)) opt ...)))
           (define (pred v) (element-is? v the-type))
           (define the-constructor (element-constructor the-type))
           binding ...))]))
;; (define-constructor name type own '(hidden ...) constructor): name is this constructor, of elements of type or of what a control makes
;; of one, which takes the properties of own, and type's but the hidden ones. It checks its options as define-element's does.
(define-syntax (define-constructor stx)
  (syntax-case stx (quote)
    [(_ name type own (quote (hidden ...)) constructor)
     (let ([its (option-names #'own)] [others (known-names #'type)])
       (unless its (raise-syntax-error #f "the names of these properties are not known here; write (properties ...), or a list from define-properties" #'own))
       (unless others (raise-syntax-error #f "not an element type whose properties are known here" #'type))
       (with-syntax ([names (remove-duplicates (append its (remq* (map syntax-e (syntax->list #'(hidden ...))) others)))])
         #'(begin
             (define the-constructor constructor)
             (define-syntax name (known-constructor #'the-constructor 'names)))))]))

;; The constructor: keywords set properties, positional arguments are children (#f dropped, a list taken apart), and a
;; non-element first argument sets the type's content property. It accepts exactly the type's
;; properties as keywords (plus #:key), so procedure-keywords lists them and Racket rejects any other
;; at the call; each value, or a signal's current value, is checked against its property's
;; contract, blaming the caller.
(define (element-constructor c)
  (element-constructor-of (element-type-name c) (element-maker (element-type-name c) c) c))
;; Makes the elements. who: what the program called, for what an error says: `column` is not `stack` (rally #404).
(define (element-maker who c)
  (define (check! name v) (check-argument who (type-property c name) v))
  (make-keyword-procedure
   (lambda (kws vals . args)
     (define el (make-element c))
     (for ([k (in-list kws)] [v (in-list vals)])
       (define name (string->symbol (keyword->string k)))
       (cond
         [(eq? name 'key) (set-element-key! el v)]
         [(and (type-property c name) (signal? v)) (check! name v) (bind-property! el name v)]
         [(type-property c name) (check! name v) (set-local! el name v)]
         [else (raise-arguments-error who (format "no property ~a" name))]))
     (define rest
       (cond
         [(and (pair? args) (not (element? (car args))) (car args) (element-type-content c))
          (check! (element-type-content c) (car args))
          (if (signal? (car args))
              (bind-property! el (element-type-content c) (car args))
              (set-local! el (element-type-content c) (car args)))
          (cdr args)]
         [else args]))
     (for ([ch (in-list (flatten rest))] #:when ch)
       (unless (element? ch) (raise-argument-error who "element?" ch))
       (add-child! who el ch))
     el)))
;; What may stand among an element's children: #f is none, and a list is the children in it (rally #289).
(define child/c (flat-rec-contract child/c #f element? (listof child/c)))
;; A constructor of elements of type c, or of what a control makes of one: without the properties named in `without`,
;; with `own`, properties of its own that go before the type's.
(define (element-constructor-of name proc c #:own [own '()] #:without [without '()]
                                #:rest [rest #f]
                                #:result [result (flat-named-contract (string->symbol (format "~a?" (element-type-name c))) (lambda (v) (element-is? v c)))])
  (define hidden (append without (map property-spec-name own)))
  (define its (for/list ([p (in-list (type-properties c))] #:unless (memq (property-spec-name p) hidden)) p))
  (define content (let ([n (element-type-content c)]) (and n (null? own) (not (memq n without)) (type-property c n))))
  (make-constructor name proc (append own its)
                    #:own (if (null? own) (filter (lambda (p) (not (hash-ref (element-type-props base-type) (property-spec-name p) #f))) its) own)
                    #:result result
                    #:rest (cond [rest rest]
                                 [(pair? own) (listof any/c)]
                                 [content (or/c (listof child/c) (cons/c (or/c signal? (property-spec-contract content)) (listof child/c)))]
                                 [else (listof child/c)])))
