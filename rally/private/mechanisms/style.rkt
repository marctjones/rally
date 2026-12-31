#lang racket/base
;; Element styles (layer 2; docs/DESIGN.md §6): how an element type looks, as data. An element style
;; is an ordered list of rules for one element type; a rule matches on exactly three things, the
;; element's states, a part, and a style class the application assigned, and sets property values.
;; Rules apply in order and the last match wins; there is no specificity arithmetic.
;;
;;   (define-element-style dial-style #:for dial
;;     [background 'surface border 'stroke radius 'radius-sm]
;;     [#:states (hover) background 'control-hover]
;;     [#:part knob #:class accent background 'accent])
;;   (element-style #:for dial clause ...)     the same rules, as an expression
;;       A clause is a rule: #:states, #:part and #:class first, each optional, then property names
;;       and values. States, parts and properties are checked while the module compiles, so a misspelt one is a syntax
;;       error at the name. Those of every element are known; those of a type's own are what its define-element declares
;;       (#:style-names), and #:for says which type. A quoted value is a name of the theme's: a colour role, a metric, a type
;;       role or an effect, whichever the property takes, which the theme checks when it is given the rules (theme.rkt).
;;       transition, a rule's own property, says which of the others take time to change (motion.rkt).
;;       draw, a part's, is a procedure (g x y w h look) that draws the part in place of the type's painter; backdrop,
;;       a whole element's, draws under what the element draws: (el g w h).
;;   (define-style-names tag #:from button #:parts (dot) #:states (open) #:properties (needle))
;;       declares what an element style that is no type's may name: a control's that gives its primitive #:style 'tag.
;;       #:from: all that another may, too
;;   (style-rule #:states '(hover) #:part #f #:class #f 'prop value ...)
;;       one rule, whose states, part and properties nothing checks: for styles that are not known until the program runs
;;   (resolve-look theme type-name part states style-class)   -> (values style-map theme-map)
;;   (apply-style! el theme)                                  sets the element's resolved style, and reports a style or a
;;       class that the theme does not have
;;
;; Resolution is a pure function of its arguments, memoised, so elements in the same state share
;; one immutable map and a state change is one lookup.
(require racket/list "../base/contract.rkt" (only-in racket/string string-join) "../drawing/theme.rkt" "../tree/element.rkt" "../drawing/style-rule.rkt"
         "../tree/look-properties.rkt" (for-syntax racket/base syntax/parse "../drawing/style-declaration.rkt" "../base/option-names.rkt"))
(provide
 element-style define-element-style define-style-names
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

(define (style-rule #:states [states '()] #:part [part #f] #:class [class #f] . kvs)
  (unless (even? (length kvs)) (raise-arguments-error 'style-rule "property and value pairs expected" "given" kvs))
  (rule-of states part class
        (for/hasheq ([k (in-list kvs)] [v (in-list (cdr kvs))] [i (in-naturals)] #:when (even? i)) (values k v))))

(begin-for-syntax
  ;; What a style may name for any element: the states Rally puts an element in (root.rkt), the look properties, those
  ;; of every element that a style is of use for, and a rule's own, transition.
  (define common-states '(hover pressed focused focus-visible disabled drop-target menu))
  (define common-parts '(focus-ring))
  ;; draw is a part's, and what follows is not: it is read from the element
  (define element-properties '(backdrop effects opacity shadow shadow-radius))
  (define (common-properties part?) (append (if part? '(draw) element-properties) '(transition) (known-names #'look-properties)))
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
      (raise-syntax-error #f (format "unknown ~a; expected ~a" what
                                     (if (null? known) "none without #:for a type that has some" (format "one of ~a" (sort known symbol<?))))
                          stx id)))
  (define (check-clause! stx c own)
    (syntax-parse c
      [c:clause
       (for ([s (in-list (syntax->list #'(c.state* ...)))])
         (check-name! stx s "state" (append (style-declaration-states own) common-states)))
       (when (syntax-e #'c.part*) (check-name! stx #'c.part* "part" (append (style-declaration-parts own) common-parts)))
       (for ([p (in-list (syntax->list #'(c.prop ...)))])
         (check-name! stx p "style property" (append (style-declaration-properties own) (common-properties (syntax-e #'c.part*)))))
       (define dup (check-duplicate-identifier (syntax->list #'(c.prop ...))))
       (when dup (raise-syntax-error #f "the rule sets this property twice" stx dup))])))

(define-syntax (element-style stx)
  (syntax-parse stx
    [(_ (~optional (~seq #:for name:id)) c:clause ...)
     (define own (if (attribute name) (declaration-of #'name stx) no-declaration))
     (for ([c (in-list (syntax->list #'(c ...)))]) (check-clause! stx c own))
     #'(list c.rule ...)]))
(define-syntax-rule (define-element-style name part ...) (define name (element-style part ...)))

(define-syntax (define-style-names stx)
  (syntax-parse stx
    [(_ name:id clause ...) (define-declaration #'name #'(clause ...) stx)]))

(define (matches? r part states style-class)
  (and (equal? (style-rule-part r) part)
       (or (not (style-rule-class r)) (eq? (style-rule-class r) style-class))
       (for/and ([s (in-list (style-rule-states r))]) (memq s states))))

(define (fold-rules rules part states style-class)
  (for*/fold ([m (hasheq)]) ([r (in-list rules)] #:when (matches? r part states style-class)
                             [(k v) (in-hash (style-rule-values r))])
    (hash-set m k v)))

(define cache (make-weak-hasheq))       ; theme -> (hash key -> look or resolved-style)
(define (clear-style-cache!) (hash-clear! cache))
;; The rules of the theme's element style called name that hold for a part in these states with this class: the application's
;; folded, and the theme's.
(define (folded-rules t name part states style-class)
  (define-values (own app) (theme-control-rules t name))
  (values (fold-rules app part states style-class) (fold-rules own part states style-class)))
;; A part's cached look: the application's rules folded, and the theme's.
(struct look (app own))
(define (cached-look t type-name part states style-class)
  (define key (list type-name part (sort states symbol<?) style-class))
  (define per-theme (hash-ref! cache t make-hash))
  (hash-ref! per-theme key
             (lambda ()
               (define-values (from-app from-theme) (folded-rules t type-name part states style-class))
               (look from-app from-theme))))
;; An element's style (tree/element/type.rkt's resolved-style, rally #798): the two as one, the application's over the theme's,
;; by the numbers of the type c. Every element of that type in that state under that theme has the same one (`eq?`). The type is
;; in the key: two types that one element style styles (#:style) number their properties differently.
(define (cached-style t c name states style-class)
  (define key (vector c name (sort states symbol<?) style-class))
  (define per-theme (hash-ref! cache t make-hash))
  (hash-ref! per-theme key
             (lambda ()
               (define-values (from-app from-theme) (folded-rules t name #f states style-class))
               (make-resolved-style c (for/fold ([m from-theme]) ([(k v) (in-hash from-app)]) (hash-set m k v))))))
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

;; An element's style: its element style's rules (the theme's, then the application's from
;; theme-refine) for its states and style class. The element style is its type's, or the one its
;; 'style property names. Lookup never walks to another element type.
(define (apply-style! el t)
  (define style (property el 'style))
  (define class (property el 'style-class))
  (when (or style class) (check-style-names! t (element-type-name (element-type el)) style class))
  (set-style! el (cached-style t (element-own-type el) (or style (element-type-name (element-type el))) (element-style-states el) class))
  (clear-flag! el 'style))
