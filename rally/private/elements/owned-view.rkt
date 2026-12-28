#lang racket/base
;; A view made by code that is not the program's own (layer 4; docs/DESIGN.md section 5, "Views from other code"; rally #411): an
;; extension's panel, a preview written by someone else.
;;
;;   (owned-view owner make-view)   what (make-view) gives, an element or inputs, made as owner's code (tree/owner.rkt)
;;
;; What owner's code makes is owner's, so the invoker is told whose callback it calls, and its timers and threads end with the owner. It
;; cannot walk past this element, whose bounds also clip what it paints (entry/reach.rkt says what else it cannot do). When make-view
;; raises, the invoker is told, and nothing shows; program code that wants something in its place asks owned-view-made?.
(require "../base/contract.rkt" "../base/geom.rkt" "../tree/element.rkt" "../tree/owner.rkt" "../tree/invoker.rkt" "../mechanisms/layout.rkt")
(provide owned-view-type
         (rename-out [make-owned-view owned-view])
         (contract-out [owned-view? (-> any/c boolean?)]
                       [owned-view-made? (-> owned-view? boolean?)]))

(define-element owned-view
  #:properties (properties [owner #f measure #:contract (or/c #f owner?)]
                           [make void measure #:contract (takes/c (-> (or/c element? inputs?)))])
  #:repaint-boundary? #t
  #:intrinsic (lambda (el) (let ([k (child-of el)]) (if k (intrinsic-size k) (size 0 0))))
  #:min-content (lambda (el) (let ([k (child-of el)]) (if k (min-content-width k) 0)))
  #:layout (lambda (el c)
             (define k (child-of el))
             (cond [k (define s (layout-child! k c))
                      (place-child! k 0 0)
                      s]
                   [else (constraints-clamp c (size 0 0))])))

(define (owned-view-made? el) (and (child-of el) #t))

(define-constructor make-owned-view owned-view-type '() '(owner make)
  (element-constructor-of 'owned-view
    (make-keyword-procedure
     (lambda (kws vals o make)
       (define el (keyword-apply owned-view kws vals '() #:owner o #:make make))
       (mark-edge! el)
       (child-of el)   ; now, so that whoever makes the view knows whether there is one
       el))
    owned-view-type #:without '(owner make) #:rest (list owner? (takes/c (-> (or/c element? inputs?))))))

;; What make gave, or #f where it raised. Made again only when the property changes.
(define (child-of el)
  (define data (element-data el))
  (define make (property el 'make))
  (unless (eq? (hash-ref data 'made-by #f) make)
    (hash-set! data 'made-by make)
    (define k
      (invoke-callback #:element el #:owner (property el 'owner) #:name 'make-view #:default #f
                       (lambda ()
                         (define v (make))
                         (cond [(element? v) v]
                               [(inputs? v) (inputs->element v)]
                               [else (raise-result-error 'owned-view "(or/c element? inputs?)" v)]))))
    (set-children! el (if k (list k) '())))
  (define kids (element-children el))
  (and (pair? kids) (car kids)))
