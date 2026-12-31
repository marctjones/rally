#lang racket/base
;; Properties (layer 1; docs/DESIGN.md §4): one kind of property, whose value comes from the first of
;; three sources that has one:
;;
;;   argument   given to the constructor: a constant or a signal's current value; or the element's own
;;              change to a property nobody bound
;;   style      the element style: the theme's rules for the element's type, states and style class,
;;              then the application's (theme-refine)
;;   default    the property's own
;;
;; Context is apart from these: a property declared #:inherits (the theme, the direction, the scale)
;; is set on a subtree and read by every element under it.
;;
;; A property is plain data: its name, default, whether it inherits, what a change to it invalidates
;; ('measure, 'arrange, 'paint, 'accessibility, 'style), the flat contract its values meet (a
;; constructor checks each keyword against it and blames the caller), and whether two of its values
;; can be compared with equal? (a painter cannot: it always counts as changed, rally #146). An "attached" property, such as
;; a grid cell, is an ordinary one set on a child and read by its parent.
;;
;; described: what the property is in a view described as data (description/view-kinds.rkt; rally #466):
;;   'data        plain data that the contract takes. A property whose contract takes a procedure is none of that: it is
;;                an event where it says so, and otherwise not in descriptions
;;   'no          not in descriptions, whatever its contract takes: a value no plain data stands for, or the element's own affair
;;   event-form   a callback that comes back as an event. value: (el argument ... -> plain data), what the event carries; #t where
;;                the kind that has the event makes it. of: the property that the person changed with it, or #f
;;
;; It also says what the manual does (rally #34): required?, that a constructor must be given it, and default-source,
;; the expression its default was written as, a datum, or #f when that is not known.
(require "../base/contract.rkt" (for-syntax racket/base))
(struct event-form (value of) #:transparent)
(define described/c (or/c 'data 'no event-form?))
(define affect/c (or/c 'measure 'arrange 'paint 'accessibility 'style))
;; property-spec checks its fields where it is made (#:guard); its accessors check what they are given,
;; so no contract is wrapped around them: every read of a property goes through one.
(provide
 (struct-out property-spec)
 takes/c
 (contract-out
  [struct event-form ([value (or/c #t procedure?)] [of (or/c #f symbol?)])]
  [make-property-spec (->* (symbol? any/c) (#:inherits? boolean? #:affects (listof affect/c) #:contract flat-contract?
                                               #:comparable? boolean? #:required? boolean? #:default-source any/c
                                               #:described described/c)
                           property-spec?)]
  [property-spec-at (-> property-spec? exact-nonnegative-integer? property-spec?)]
  [property-spec-affects-layout? (-> property-spec? boolean?)]
  [property-accepts? (-> property-spec? any/c boolean?)]
  [property-same? (-> property-spec? any/c any/c boolean?)]))

;; index: the property's number in the element type that has it (element/type.rkt), or #f for one that is in no type yet: a list of
;; properties may serve several types, and each gets its own copy with its number there (property-spec-at).
(struct property-spec (name default inherits? affects contract comparable? required? default-source described index) #:transparent
  #:guard (struct-guard/c symbol? any/c boolean? (listof affect/c) flat-contract? boolean? boolean? any/c described/c
                          (or/c #f exact-nonnegative-integer?)))
(define (property-spec-at p index) (if (eqv? index (property-spec-index p)) p (struct-copy property-spec p [index index])))

(define (make-property-spec name default #:inherits? [inherits? #f] #:affects [affects '(paint)] #:contract [c any/c]
                            #:comparable? [comparable? #t] #:required? [required? #f] #:default-source [source #f]
                            #:described [described 'data])
  (property-spec name default inherits? affects c comparable? required? source described #f))

;; (takes/c (-> argument ... result)): a flat contract on a callback. It checks that a procedure takes that many arguments,
;; which is all that can be told of it unwrapped, and its name, in an error and in the manual, says what they are.
(define-syntax (takes/c stx)
  (syntax-case stx ()
    [(_ (arrow argument ... result))
     #`(flat-named-contract '(arrow argument ... result)
                            (lambda (v) (and (procedure? v) (procedure-arity-includes? v #,(length (syntax->list #'(argument ...)))))))]))

;; Whether v meets p's contract.
(define (property-accepts? p v) (and ((flat-contract-predicate (property-spec-contract p)) v) #t))

;; Whether giving p the value b where it had a is no change.
(define (property-same? p a b) (and (property-spec-comparable? p) (equal? a b)))

(define (property-spec-affects-layout? p)
  (and (or (memq 'measure (property-spec-affects p)) (memq 'arrange (property-spec-affects p))) #t))
