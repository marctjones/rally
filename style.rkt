#lang racket/base
;; Element styles (layer 2; docs/DESIGN.md §6): how an element type looks, as data. An element style
;; is an ordered list of rules for one element type; a rule matches on exactly three things, the
;; element's states, a part, and a style class the application assigned, and sets property values.
;; Rules apply in order and the last match wins; there is no specificity arithmetic.
;;
;;   (define-element-style dial-style
;;     [background 'surface border 'stroke radius 'radius-sm]
;;     [#:states (hover) background 'control-hover]
;;     [#:part knob #:class accent background 'accent])
;;   (element-style clause ...)             the same rules, as an expression
;;       A clause is a rule: #:states, #:part and #:class first, each optional, then property names
;;       and values. A quoted name is a name of the theme's: a colour role, a metric or a type role,
;;       whichever the property takes. States, properties and theme names are checked while the
;;       module compiles, so a misspelt one is a syntax error at the name. Names of your own are
;;       declared first: #:with-states (open), #:with-properties (needle), #:with-names (brand).
;;       transition, a rule's own property, says which of the others take time to change (motion.rkt).
;;   (style-rule #:states '(hover) #:part #f #:class #f 'prop value ...)
;;       one rule, unchecked: for styles that are not known until the program runs
;;   (resolve-look theme type-name part states style-class)   -> (values style-map theme-map)
;;   (apply-style! el theme)                                  sets the element's resolved style, and reports a style or a
;;       class that the theme does not have
;;
;; Resolution is a pure function of its arguments, memoised, so elements in the same state share
;; one immutable map and a state change is one lookup.
(require racket/list racket/contract/base (only-in racket/string string-join) "theme.rkt" "private/element.rkt"
         (for-syntax racket/base racket/list syntax/parse "private/style-names.rkt"))
(provide
 element-style define-element-style
 (contract-out
  [style-rule? (-> any/c boolean?)]
  [style-rule-states (-> style-rule? (listof symbol?))]
  [style-rule-part (-> style-rule? (or/c #f symbol?))]
  [style-rule-class (-> style-rule? (or/c #f symbol?))]
  [style-rule-values (-> style-rule? (hash/c symbol? any/c #:immutable #t #:flat? #t))]
  [style-rule (->* () (#:states (listof symbol?) #:part (or/c #f symbol?) #:class (or/c #f symbol?)) #:rest list? style-rule?)]
  [resolve-look (-> theme? symbol? (or/c #f symbol?) (listof symbol?) (or/c #f symbol?) (values hash? hash?))]
  [apply-style! (-> element? theme? any)]
  [clear-style-cache! (-> any)]))

;; states: every one must be among the element's; part: #f matches the element itself;
;; class: #f matches any style class. values: a hasheq of property -> value.
(struct style-rule (states part class values) #:transparent #:constructor-name rule-of #:omit-define-syntaxes)
(define (style-rule #:states [states '()] #:part [part #f] #:class [class #f] . kvs)
  (unless (even? (length kvs)) (raise-arguments-error 'style-rule "property and value pairs expected" "given" kvs))
  (rule-of states part class
        (for/hasheq ([k (in-list kvs)] [v (in-list (cdr kvs))] [i (in-naturals)] #:when (even? i)) (values k v))))

(begin-for-syntax
  (define-splicing-syntax-class own-names
    (pattern (~seq (~alt (~optional (~seq #:with-states (state:id ...)))
                         (~optional (~seq #:with-properties (prop:id ...)))
                         (~optional (~seq #:with-names (name:id ...))))
                   ...)
      #:attr states (map syntax-e (or (attribute state) '()))
      #:attr props (map syntax-e (or (attribute prop) '()))
      #:attr names (map syntax-e (or (attribute name) '()))))
  (define-syntax-class clause
    (pattern [(~alt (~optional (~seq #:states (state:id ...)))
                    (~optional (~seq #:part part:id))
                    (~optional (~seq #:class class:id)))
              ...
              (~seq prop:id value:expr) ...]
      #:with (state* ...) (or (attribute state) '())
      #:with part* (or (attribute part) #'#f)
      #:with class* (or (attribute class) #'#f)
      #:with rule #'(style-rule #:states '(state* ...) #:part 'part* #:class 'class* (~@ 'prop value) ...)))
  ;; id must be among known; the error is at id and lists them
  (define (check-name! stx id what known)
    (unless (memq (syntax-e id) known)
      (raise-syntax-error #f (format "unknown ~a; expected one of ~a" what (sort known symbol<?)) stx id)))
  (define (check-clause! stx c own-states own-props own-names)
    (syntax-parse c
      [c:clause
       (for ([s (in-list (syntax->list #'(c.state* ...)))])
         (check-name! stx s "state" (append own-states style-states)))
       (for ([p (in-list (syntax->list #'(c.prop ...)))] [v (in-list (syntax->list #'(c.value ...)))])
         (check-name! stx p "style property" (append own-props (hash-keys style-properties)))
         (define names (hash-ref style-properties (syntax-e p) #f))
         (syntax-parse v
           #:literals (quote)
           [(quote n:id) #:when names (check-name! stx #'n (format "theme name for ~a" (syntax-e p)) (append own-names names))]
           [_ (void)]))
       (define dup (check-duplicate-identifier (syntax->list #'(c.prop ...))))
       (when dup (raise-syntax-error #f "the rule sets this property twice" stx dup))])))

(define-syntax (element-style stx)
  (syntax-parse stx
    [(_ own:own-names c:clause ...)
     (for ([c (in-list (syntax->list #'(c ...)))])
       (check-clause! stx c (attribute own.states) (attribute own.props) (attribute own.names)))
     #'(list c.rule ...)]))
(define-syntax-rule (define-element-style name part ...) (define name (element-style part ...)))

(define (matches? r part states style-class)
  (and (equal? (style-rule-part r) part)
       (or (not (style-rule-class r)) (eq? (style-rule-class r) style-class))
       (for/and ([s (in-list (style-rule-states r))]) (memq s states))))

(define (fold-rules rules part states style-class)
  (for*/fold ([m (hasheq)]) ([r (in-list rules)] #:when (matches? r part states style-class)
                             [(k v) (in-hash (style-rule-values r))])
    (hash-set m k v)))

(define cache (make-weak-hasheq))       ; theme -> (hash key -> (cons style theme))
(define (clear-style-cache!) (hash-clear! cache))
;; A cached look: the application's rules folded, the theme's, and the two as one map (the
;; application's over the theme's), which every element in that state shares.
(struct look (app own merged))
(define (cached-look t type-name part states style-class)
  (define key (list type-name part (sort states symbol<?) style-class))
  (define per-theme (hash-ref! cache t make-hash))
  (hash-ref! per-theme key
             (lambda ()
               (define-values (own app) (theme-control-rules t type-name))
               (define from-app (fold-rules app part states style-class))
               (define from-theme (fold-rules own part states style-class))
               (look from-app from-theme
                     (for/fold ([m from-theme]) ([(k v) (in-hash from-app)]) (hash-set m k v))))))
(define (resolve-look t type-name part states style-class)
  (define l (cached-look t type-name part states style-class))
  (values (look-app l) (look-own l)))

;; A style or a class that an application gave and the theme has no rules for is almost surely misspelt, and would only
;; show as a control that looks wrong (rally #321). It is said once for each theme and not raised: a frame is being drawn,
;; and a theme set later may never have heard of an extension's style. A theme without any element styles styles nothing.
(define-logger rally)
(define checked (make-weak-hasheq))     ; theme -> (hash (list type-name style style-class) -> #t)
(define (check-style-names! t type-name style style-class)
  (define per-theme (hash-ref! checked t make-hash))
  (define key (list type-name style style-class))
  (unless (hash-ref per-theme key #f)
    (hash-set! per-theme key #t)
    (define styles (theme-style-names t))
    (define name (or style type-name))
    (define (classes-of name)
      (define-values (own app) (theme-control-rules t name))
      (sort (remove-duplicates (filter-map style-rule-class (append own app))) symbol<?))
    (define (listed names) (if (null? names) "none" (string-join (map symbol->string names) ", ")))
    (cond
      [(null? styles) (void)]
      [(and style (not (memq style styles)))
       (define classes (classes-of type-name))
       (log-rally-error "~a: the theme has no element style for #:style '~a; it has: ~a~a" type-name style (listed styles)
                        (if (null? classes) "" (format ". For #:style-class, '~a has: ~a" type-name (listed classes))))]
      [(and style-class (not (memq style-class (classes-of name))))
       (log-rally-error "~a: the theme's element style '~a has no rule for #:style-class '~a; it has: ~a"
                        type-name name style-class (listed (classes-of name)))])))

;; An element's style map: its element style's rules (the theme's, then the application's from
;; theme-refine) for its states and style class. The element style is its type's, or the one its
;; 'style property names. Lookup never walks to another element type.
(define (apply-style! el t)
  (define style (property el 'style))
  (define class (property el 'style-class))
  (when (or style class) (check-style-names! t (element-type-name (element-type el)) style class))
  (define l (cached-look t (or style (element-type-name (element-type el))) #f (element-style-states el) class))
  (set-element-style-map! el (look-merged l))
  (clear-flag! el 'style))
