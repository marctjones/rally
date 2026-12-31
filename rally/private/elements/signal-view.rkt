#lang racket/base
;; Structure that follows a signal (layer 4; docs/DESIGN.md §5): signal-view swaps one element,
;; keyed-view keeps a list of them.
;;
;; signal-view: the element a signal's value calls for. When the value changes, the child is made
;; again from it; with #:keep? each child made is kept by its value, so switching back shows the same
;; element, with its scroll and selection. The child fills the signal-view, which sizes itself to it.
;;
;;   (signal-view page (lambda (i) (list-ref pages i)) #:keep? #t)
;;   (signal-view mode (lambda (m) (if (eq? m 'edit) (editor) (viewer))))
;;
;; keyed-view: the elements of a list a signal holds. Each item has one element, made by (make item)
;; the first time its key appears and kept, with its state, while the item stays. One that changed under its key is
;; made again, and takes over what the person did there. The elements are a
;; column, or a row with #:orientation 'horizontal, that takes a column's keywords.
;;
;;   (keyed-view files (lambda (f) (file-row f)) #:key file-path #:gap 2)
;;
;; For either, make may give inputs (element.rkt) in place of an element. Then a change updates the
;; element made before, when it is of the same type, in what differs: what is the same is not made,
;; set or laid out again (rally #146).
;;
;;   (signal-view doc (lambda (d) (inputs text-type (doc-title d))))
;;
;; Both take the keywords of the element they make, checked against its properties; the two positional arguments are
;; checked here.
(require (only-in "../base/site.rkt" placed) "../base/contract.rkt" "../base/geom.rkt" "../tree/signal.rkt" "../tree/element.rkt" "../tree/invoker.rkt" "../mechanisms/layout.rkt" "../runtime/view.rkt")
(provide signal-view-type
         (rename-out [make-signal-view signal-view]) keyed-view   ; constructors, which carry their contracts
         (contract-out [signal-view? (-> any/c boolean?)]
                       [signal-view-child (-> signal-view? element?)]))

(define (check-arguments who v make)
  (unless (signal? v) (placed (raise-argument-error who "signal?" 0 v make)))
  (unless (and (procedure? make) (procedure-arity-includes? make 1))
    (placed (raise-argument-error who "(-> any/c (or/c element? inputs?))" 1 v make))))

(define-element signal-view
  #:properties (properties [value #f measure accessibility]
                 [make (lambda (v) (placed (raise-argument-error 'signal-view "#:make" v))) measure
                       #:contract (takes/c (-> any/c (or/c element? inputs?)))]
                 [keep? #f #:contract boolean?])
  #:keeps '(kept)
  #:intrinsic (lambda (el) (intrinsic-size (signal-view-child el)))
  #:min-content (lambda (el) (min-content-width (signal-view-child el)))
  #:layout (lambda (el c)
             (define k (signal-view-child el))
             (define s (layout-child! k c))
             (place-child! k 0 0)
             s))

;; the two positional arguments of both
(define signal-and-make/c (list signal? (takes/c (-> any/c (or/c element? inputs?)))))

(define-constructor make-signal-view signal-view-type '() '(value make)
  (element-constructor-of 'signal-view
    (make-keyword-procedure
     (lambda (kws vals v make)
       (check-arguments 'signal-view v make)
       (keyword-apply signal-view kws vals '() #:value v #:make make)))
    signal-view-type #:without '(value make) #:rest signal-and-make/c))

;; its own #:key is what names an item, not the element's
(define-constructor keyed-view stack-type '() '()
  (element-constructor-of 'keyed-view
   (make-keyword-procedure
   (lambda (kws vals v make)
     (check-arguments 'keyed-view v make)
     (define given (for/hasheq ([k (in-list kws)] [x (in-list vals)]) (values k x)))
     (define key (hash-ref given '#:key (lambda () (placed (raise-arguments-error 'keyed-view "needs #:key, what names an item")))))
     (unless (and (procedure? key) (procedure-arity-includes? key 1))
       (placed (raise-argument-error 'keyed-view "(-> any/c any/c)" key)))
     (define orientation (hash-ref given '#:orientation 'vertical))
     (define stack
       (case orientation
         [(vertical) column] [(horizontal) row]
         [else (placed (raise-argument-error 'keyed-view "(or/c 'horizontal 'vertical)" orientation))]))
     (define-values (stack-kws stack-vals)
       (for/lists (ks xs) ([k (in-list kws)] [x (in-list vals)] #:unless (memq k '(#:key #:orientation))) (values k x)))
     (keyed-children! (keyword-apply stack stack-kws stack-vals '()) v #:key key #:make make)))
   stack-type #:rest signal-and-make/c))

;; With #:keep?, 'kept is a table: value -> (cons el child), el the signal-view that made the child. One made again from
;; changed code has the table of the one before it (#:keeps): it makes its own child for a value when that is shown, which
;; takes over what the person did to the earlier one.
(define (kept-child el keep v made)
  (define was (hash-ref keep v #f))
  (cond [(and was (eq? (car was) el)) (cdr was)]
        [else (define k (made))
              (when (and k was) (carry-state! (cdr was) k))
              (when k (hash-set! keep v (cons el k)))
              k]))

;; The element made for the value now, made on first need.
;; A make that raises, or gives something else, is told to the invoker, once for the value. The view then keeps the child it has, or an
;; empty one, until the next value.
(define (signal-view-child el)
  (define v (property el 'value))
  (define data (element-data el))
  (cond
    [(and (hash-has-key? data 'child) (equal? (hash-ref data 'shown) v)) (hash-ref data 'child)]
    [else
     (define keep (and (property el 'keep?) (hash-ref! data 'kept make-hash)))
     (define before (hash-ref data 'child #f))
     (define (made)
       (invoke-callback #:element el #:name 'make #:default #f
         (lambda ()
           (define k ((property el 'make) v))
           (cond [(element? k) k]
                 [(not (inputs? k)) (element-error el (raise-result-error 'signal-view "(or/c element? inputs?)" k))]
                 ;; a kept child stays as it is, for its own value to come back to
                 [(or keep (not before)) (inputs->element k)]
                 [else (update-element! before k)]))))
     (define k (or (if keep (kept-child el keep v made) (made)) before (column)))
     (hash-set! data 'shown v)
     (hash-set! data 'child k)
     (unless (equal? (element-children el) (list k)) (set-children! el (list k)))
     k]))
