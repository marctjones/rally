#lang racket/base
;; Properties (layer 1; design §6, "One property kind"): one kind of property, whose value comes from
;; the first of these levels that has one, in this fixed order:
;;
;;   animation   a running animation's value
;;   local       set on the element (set-property!, or the constructor's keyword)
;;   style       the application's rules for the element's class (theme-refine)
;;   theme       the element style's rules for the class
;;   inherited   the parent's value, for a property declared #:inherits? (the theme, the direction)
;;   default     the property's own
;;
;; A property is plain data: its name, default, whether it inherits, what a change to it invalidates
;; ('measure, 'arrange, 'paint, 'accessibility), and the contract its values meet (a flat contract; a
;; constructor checks each keyword against it and blames the caller). "Attached" properties, such as a grid cell, are
;; ordinary properties set on a child and read by its parent.
(require racket/contract/base)
(provide (struct-out property-spec) make-property-spec levels property-spec-affects-layout? property-accepts?)

(struct property-spec (name default inherits? affects contract) #:transparent)

(define levels '(animation local style theme inherited default))

(define (make-property-spec name default #:inherits? [inherits? #f] #:affects [affects '(paint)] #:contract [c any/c])
  (unless (symbol? name) (raise-argument-error 'make-property-spec "symbol?" name))
  (for ([a (in-list affects)])
    (unless (memq a '(measure arrange paint accessibility style))
      (raise-argument-error 'make-property-spec "(listof (or/c 'measure 'arrange 'paint 'accessibility 'style))" affects)))
  (unless (flat-contract? c) (raise-argument-error 'make-property-spec "flat-contract?" c))
  (property-spec name default inherits? affects c))

;; Whether v meets p's contract.
(define (property-accepts? p v) ((flat-contract-predicate (property-spec-contract p)) v))

(define (property-spec-affects-layout? p) (and (or (memq 'measure (property-spec-affects p)) (memq 'arrange (property-spec-affects p))) #t))
