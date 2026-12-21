#lang racket/base
;; dyn (layer 4; primitive): the one child that a value calls for. When the value changes (it is
;; usually an observable), the child is made again from it; with #:keep? each child made is kept by
;; its value, so switching back shows the same element, with its scroll and selection.
;;
;;   (dyn page (lambda (i) (list-ref pages i)) #:keep? #t)
;;   (dyn mode (lambda (m) (if (eq? m 'edit) (editor) (viewer))))
;;
;; The child fills the dyn, which sizes itself to the child.
(require racket/contract/base "../geom.rkt" "../element.rkt" "../layout.rkt")
(provide dyn dyn-class dyn? dyn-child)

;; (dyn value make #:keep? k ...): the value and the maker are positional, as in gui-easy; every other
;; keyword is an element's (#:grow, #:key ...).
(define dyn
  (make-keyword-procedure
   (lambda (kws vals v make) (keyword-apply dyn-element kws vals '() #:value v #:make make))))

;; The element made for the dyn's value now, made on first need.
(define (dyn? v) (dyn-element? v))

(define (dyn-child el)
  (define v (prop-ref el 'value))
  (define data (element-data el))
  (cond
    [(and (hash-has-key? data 'child) (equal? (hash-ref data 'shown) v)) (hash-ref data 'child)]
    [else
     (define keep (and (prop-ref el 'keep?) (hash-ref! data 'kept make-hash)))
     (define k (if keep (hash-ref! keep v (lambda () ((prop-ref el 'make) v))) ((prop-ref el 'make) v)))
     (unless (element? k)
       (raise-result-error 'dyn "element?" k))
     (hash-set! data 'shown v)
     (hash-set! data 'child k)
     (set-children! el (list k))
     k]))

(define-element dyn-element
  #:props (props [value #f measure a11y]
                 [make (lambda (v) (raise-argument-error 'dyn "#:make" v)) measure
                       #:contract (procedure-arity-includes/c 1)]
                 [keep? #f #:contract boolean?])
  #:intrinsic (lambda (el) (intrinsic-size (dyn-child el)))
  #:layout (lambda (el c)
             (define k (dyn-child el))
             (define s (layout-child! k c))
             (place-child! k 0 0)
             s))

(define dyn-class dyn-element-class)
