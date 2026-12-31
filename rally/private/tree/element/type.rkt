#lang racket/base
;; An element type: the descriptor that define-element makes, and the types that this process has (docs/DESIGN.md §4).
(require racket/fixnum "../property.rkt")
(provide (struct-out element-type-struct) element-type** type-property type-properties current-live-redefinition? register-element-type! latest
         element-type-replaced? element-types
         property-name-number type-slot-index type-index-of-name slot-limit word-slots
         none (struct-out resolved-style) make-resolved-style)

;; ---- classes --------------------------------------------------------------------------------------

(struct element-type (name source props content intrinsic layout paint hit on-event focusable? states
                      role semantics merge-children? exclude-children? rows row-texts active-row out-of-flow?
                      relayout-boundary? repaint-boundary? child-boundaries? damage-differences? edits cursor drag drop min-content paint-over outline overflow pans keeps
                      outside?   ; whether a program defines it, and not Rally: its hooks then go through the invoker (call-hook)
                      ;; the properties by their numbers (below): how many, each one's property-spec, and each one's default
                      slot-count specs defaults
                      ;; a property's name number -> its number in this type, or -1; made longer when a later name is asked (type-slot-index)
                      [name-index #:mutable]
                      ;; the style of an element that no rule says anything of: every new element's (resolved-style, below)
                      unstyled
                      [next #:auto #:mutable])   ; the type that replaced this one, or #f
  #:auto-value #f
  #:name element-type-struct #:constructor-name element-type*)
;; The same by name, so that a field added later shifts nothing (rally #797).
(define (element-type** #:name name #:source source #:props props #:content content #:intrinsic intrinsic #:layout layout #:paint paint
                        #:hit hit #:on-event on-event #:focusable? focusable? #:states states #:role role #:semantics semantics
                        #:merge-children? merge-children? #:exclude-children? exclude-children? #:rows rows #:row-texts row-texts
                        #:active-row active-row #:out-of-flow? out-of-flow? #:relayout-boundary? relayout-boundary?
                        #:repaint-boundary? repaint-boundary? #:child-boundaries? child-boundaries? #:damage-differences? damage-differences?
                        #:edits edits #:cursor cursor #:drag drag #:drop drop #:min-content min-content #:paint-over paint-over
                        #:outline outline #:overflow overflow #:pans pans #:keeps keeps #:outside? outside?
                        #:specs specs #:defaults defaults)
  (element-type* name source props content intrinsic layout paint hit on-event focusable? states
                 role semantics merge-children? exclude-children? rows row-texts active-row out-of-flow?
                 relayout-boundary? repaint-boundary? child-boundaries? damage-differences? edits cursor drag drop min-content paint-over outline overflow pans keeps
                 outside? (vector-length specs) specs defaults (make-fxvector 0)
                 (resolve-style props defaults (hasheq))))

;; ---- a resolved style (docs/DESIGN.md §4, rally #798) ---------------------------------------------------------------------
;;
;; What no element was given and no rule says: one value, which no property can have.
(define none (string->uninterned-symbol "none"))
;; What a theme's rules say of the elements of one type in one state with one style class (mechanisms/style.rkt), which all of
;; those share; it is never changed.
;;   given     by the type's numbers: what the rules give the property, or `none`
;;   resolved  the same over the type's defaults: what a read falls to when the element was not given the property
;;   extra     what the rules say under names that are no property of the type (`transition`, a look's value for a type that
;;             has no such property), by name
;;   map       all of it by name, as the rules gave it; `eq?` on it is `eq?` on the style
(struct resolved-style (given resolved extra map))
(define (resolve-style props defaults map)
  (define given (make-vector (vector-length defaults) none))
  (define extra
    (for/fold ([extra (hasheq)]) ([(name v) (in-hash map)])
      (define p (hash-ref props name #f))
      (cond [p (vector-set! given (property-spec-index p) v) extra]
            [else (hash-set extra name v)])))
  (resolved-style (vector->immutable-vector given)
                  (vector->immutable-vector (for/vector #:length (vector-length defaults) ([g (in-vector given)] [d (in-vector defaults)])
                                              (if (eq? g none) d g)))
                  extra map))
;; The style that the rules folded into map give an element of type c.
(define (make-resolved-style c map)
  (if (hash-empty? map) (element-type-unstyled c) (resolve-style (element-type-props c) (element-type-defaults c) map)))

;; ---- properties by number (docs/DESIGN.md §4, rally #797) ---------------------------------------------------------------
;;
;; Each property of a type has a number from 0: the properties that every element has come first, in one order, so each of those has
;; the same number in every type; the type's own follow as declared. An element keeps what it was given by these numbers
;; (slots.rkt), and a style and the defaults are vectors by them.
;;
;; What an element was given is marked in two fixnums of word-slots bits each, so a type has at most slot-limit properties.
(define word-slots 60)
(define slot-limit (* 2 word-slots))
;; A read by a literal name that is not every element's is written where the element's type is not known. The name gets a number of
;; its own, once for the process, when the module that reads it starts; each type keeps a vector from those to its own numbers.
;; The table is swapped whole, so any thread may ask.
(define name-numbers (box (hasheq)))
(define (property-name-number name)
  (define now (unbox name-numbers))
  (or (hash-ref now name #f)
      (let ([n (hash-count now)])
        (if (box-cas! name-numbers now (hash-set now name n)) n (property-name-number name)))))
;; The number that the property with name number nn has in c, or -1 when c has no such property.
(define (type-slot-index c nn)
  (define known (element-type-name-index c))
  (if (fx< nn (fxvector-length known))
      (fxvector-ref known nn)
      (fxvector-ref (index-names! c) nn)))
;; Brings c's vector up to all the names that have numbers now. Two threads that do so at once make the same vector.
(define (index-names! c)
  (define names (unbox name-numbers))
  (define known (make-fxvector (hash-count names) -1))
  (for ([(name nn) (in-hash names)])
    (define p (hash-ref (element-type-props c) name #f))
    (when p (fxvector-set! known nn (type-index-of-name c name))))
  (set-element-type-name-index! c known)
  known)
;; By a name that is not literal: its number in c, or #f.
(define (type-index-of-name c name)
  (define p (hash-ref (element-type-props c) name #f))
  (and p (property-spec-index p)))

(define (type-property c name) (hash-ref (element-type-props c) name #f))
(define (type-properties c) (hash-values (element-type-props c)))

;; The types defined in this process: (cons source name) -> element type, the latest definition of each.
(define registry (make-hash))
;; Whether a type that is defined again replaces the earlier one in the elements that are there. Two modules' test
;; cases may each define a type of one name, so only a program that is being developed says yes.
(define current-live-redefinition? (make-parameter #f (lambda (v) (and v #t))))
(define (register-element-type! t)
  (define key (cons (element-type-source t) (element-type-name t)))
  (define before (hash-ref registry key #f))
  (when (and before (current-live-redefinition?)) (set-element-type-next! before t))
  (hash-set! registry key t)
  t)
(define (latest t) (let ([n (element-type-next t)]) (if n (latest n) t)))
(define (element-type-replaced? t) (and (element-type-next t) #t))
(define (element-types) (hash-values registry))
