#lang racket/base
;; An element type: the descriptor that define-element makes, and the types that this process has (docs/DESIGN.md §4).
(provide (struct-out element-type-struct) type-property type-properties current-live-redefinition? register-element-type! latest
         element-type-replaced? element-types)

;; ---- classes --------------------------------------------------------------------------------------

(struct element-type (name source props content intrinsic layout paint hit on-event focusable? states
                      role semantics merge-children? exclude-children? rows row-texts active-row out-of-flow?
                      relayout-boundary? repaint-boundary? child-boundaries? damage-differences? edits cursor drag drop min-content paint-over outline overflow pans keeps
                      outside?   ; whether a program defines it, and not Rally: its hooks then go through the invoker (call-hook)
                      [next #:auto #:mutable])   ; the type that replaced this one, or #f
  #:auto-value #f
  #:name element-type-struct #:constructor-name element-type*)

(define (type-property c name) (hash-ref (element-type-props c) name #f))
(define (type-properties c) (hash-values (element-type-props c)))

;; The types defined in this process: (cons source name) -> element type, the latest definition of each. A table that is never changed,
;; in a box that is swapped whole: modules that define types may be loaded by several threads at once (rally #780).
(define registry (box (hash)))
;; Whether a type that is defined again replaces the earlier one in the elements that are there. Two modules' test
;; cases may each define a type of one name, so only a program that is being developed says yes.
(define current-live-redefinition? (make-parameter #f (lambda (v) (and v #t))))
(define (register-element-type! t)
  (define key (cons (element-type-source t) (element-type-name t)))
  (let swap ()
    (define old (unbox registry))
    (cond [(box-cas! registry old (hash-set old key t))
           (define before (hash-ref old key #f))
           (when (and before (current-live-redefinition?)) (set-element-type-next! before t))]
          [else (swap)]))
  t)
(define (latest t) (let ([n (element-type-next t)]) (if n (latest n) t)))
(define (element-type-replaced? t) (and (element-type-next t) #t))
(define (element-types) (hash-values (unbox registry)))
