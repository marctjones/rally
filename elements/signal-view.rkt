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
;; the first time its key appears and kept, with its state, while the key stays. The elements are a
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
;; Both take the keywords of the element they make, and those are checked against its properties, so
;; their contracts leave the keywords open and the two positional arguments are checked here.
(require racket/contract/base "../geom.rkt" "../signal.rkt" "../private/element.rkt" "../layout.rkt" "../view.rkt")
(provide signal-view-type
         (contract-out [rename make-signal-view signal-view (unconstrained-domain-> signal-view?)]
                       [keyed-view (unconstrained-domain-> element?)]
                       [signal-view? (-> any/c boolean?)]
                       [signal-view-child (-> signal-view? element?)]))

(define (check-arguments who v make)
  (unless (signal? v) (raise-argument-error who "signal?" 0 v make))
  (unless (and (procedure? make) (procedure-arity-includes? make 1))
    (raise-argument-error who "(-> any/c (or/c element? inputs?))" 1 v make)))

(define make-signal-view
  (procedure-rename
   (make-keyword-procedure
    (lambda (kws vals v make)
      (check-arguments 'signal-view v make)
      (keyword-apply signal-view kws vals '() #:value v #:make make)))
   'signal-view))

(define keyed-view
  (make-keyword-procedure
   (lambda (kws vals v make)
     (check-arguments 'keyed-view v make)
     (define given (for/hasheq ([k (in-list kws)] [x (in-list vals)]) (values k x)))
     (define key (hash-ref given '#:key (lambda () (raise-arguments-error 'keyed-view "needs #:key, what names an item"))))
     (unless (and (procedure? key) (procedure-arity-includes? key 1))
       (raise-argument-error 'keyed-view "(-> any/c any/c)" key))
     (define orientation (hash-ref given '#:orientation 'vertical))
     (define stack
       (case orientation
         [(vertical) column] [(horizontal) row]
         [else (raise-argument-error 'keyed-view "(or/c 'horizontal 'vertical)" orientation)]))
     (define-values (stack-kws stack-vals)
       (for/lists (ks xs) ([k (in-list kws)] [x (in-list vals)] #:unless (memq k '(#:key #:orientation))) (values k x)))
     (keyed-children! (keyword-apply stack stack-kws stack-vals '()) v #:key key #:make make))))

;; The element made for the value now, made on first need.
(define (signal-view-child el)
  (define v (property el 'value))
  (define data (element-data el))
  (cond
    [(and (hash-has-key? data 'child) (equal? (hash-ref data 'shown) v)) (hash-ref data 'child)]
    [else
     (define keep (and (property el 'keep?) (hash-ref! data 'kept make-hash)))
     (define (made)
       (define k ((property el 'make) v))
       (cond [(element? k) k]
             [(not (inputs? k)) (raise-result-error 'signal-view "(or/c element? inputs?)" k)]
             ;; a kept child stays as it is, for its own value to come back to
             [(or keep (not (hash-ref data 'child #f))) (inputs->element k)]
             [else (update-element! (hash-ref data 'child) k)]))
     (define k (if keep (hash-ref! keep v made) (made)))
     (hash-set! data 'shown v)
     (hash-set! data 'child k)
     (unless (equal? (element-children el) (list k)) (set-children! el (list k)))
     k]))

(define-element signal-view
  #:properties (properties [value #f measure accessibility]
                 [make (lambda (v) (raise-argument-error 'signal-view "#:make" v)) measure
                       #:contract (procedure-arity-includes/c 1)]
                 [keep? #f #:contract boolean?])
  #:intrinsic (lambda (el) (intrinsic-size (signal-view-child el)))
  #:min-content (lambda (el) (min-content-width (signal-view-child el)))
  #:layout (lambda (el c)
             (define k (signal-view-child el))
             (define s (layout-child! k c))
             (place-child! k 0 0)
             s))
