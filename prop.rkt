#lang racket/base
;; Properties (layer 1; design §6, "One property kind"): one kind of property, whose value comes from
;; the first of these levels that has one, in this fixed order:
;;
;;   animation   a running animation's value
;;   local       set on the element (set-prop!, or the constructor's keyword)
;;   style       the application's rules for the element's class (theme-refine)
;;   theme       the control theme's rules for the class
;;   inherited   the parent's value, for a property declared #:inherits? (the theme, the direction)
;;   default     the property's own
;;
;; A property is plain data: its name, default, whether it inherits, and what a change to it
;; invalidates ('measure, 'arrange, 'paint, 'a11y). "Attached" properties, such as a grid cell, are
;; ordinary properties set on a child and read by its parent.
(provide (struct-out prop) make-prop levels prop-affects-layout?)

(struct prop (name default inherits? affects) #:transparent)

(define levels '(animation local style theme inherited default))

(define (make-prop name default #:inherits? [inherits? #f] #:affects [affects '(paint)])
  (unless (symbol? name) (raise-argument-error 'make-prop "symbol?" name))
  (for ([a (in-list affects)])
    (unless (memq a '(measure arrange paint a11y style))
      (raise-argument-error 'make-prop "(listof (or/c 'measure 'arrange 'paint 'a11y 'style))" affects)))
  (prop name default inherits? affects))

(define (prop-affects-layout? p) (and (or (memq 'measure (prop-affects p)) (memq 'arrange (prop-affects p))) #t))
