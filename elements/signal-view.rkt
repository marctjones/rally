#lang racket/base
;; signal-view (layer 4; primitive): the elements a signal's value calls for.
;;
;; One element. When the value changes, the child is made again from it; with #:keep? each child
;; made is kept by its value, so switching back shows the same element, with its scroll and
;; selection. The child fills the signal-view, which sizes itself to the child.
;;
;;   (signal-view page (lambda (i) (list-ref pages i)) #:keep? #t)
;;   (signal-view mode (lambda (m) (if (eq? m 'edit) (editor) (viewer))))
;;
;; A list, given #:key. The value is a list; each item has one element, made by (make item) the
;; first time its key appears and kept, with its state, while the key stays. The elements are a
;; column (or a row, with #:orientation 'horizontal) that takes a column's keywords.
;;
;;   (signal-view files (lambda (f) (file-row f)) #:key file-path #:gap 2)
(require racket/contract/base "../geom.rkt" "../private/element.rkt" "../layout.rkt" "../view.rkt")
(provide (rename-out [make-signal-view signal-view]) signal-view-type
         (contract-out [signal-view? (-> any/c boolean?)]
                       [signal-view-child (-> signal-view? (or/c #f element?))]))

(define make-signal-view
  (procedure-rename
   (make-keyword-procedure
    (lambda (kws vals v make)
      (define pairs (map cons kws vals))
      (cond
        [(assq '#:key pairs)
         => (lambda (key-pair)
              (define rest (filter (lambda (p) (not (memq (car p) '(#:key #:orientation)))) pairs))
              ;; a column, or a row with #:orientation 'horizontal (the stack's own keyword)
              (define stack (case (cond [(assq '#:orientation pairs) => cdr] [else 'vertical])
                              [(horizontal) row] [(vertical) column]
                              [else (raise-argument-error 'signal-view "(or/c 'horizontal 'vertical)"
                                                          (cdr (assq '#:orientation pairs)))]))
              (define container (keyword-apply stack (map car rest) (map cdr rest) '()))
              (keyed-children! container v #:key (cdr key-pair) #:make make))]
        [else (keyword-apply signal-view kws vals '() #:value v #:make make)])))
   'signal-view))

;; The element made for the value now, made on first need.
(define (signal-view-child el)
  (define v (property el 'value))
  (define data (element-data el))
  (cond
    [(and (hash-has-key? data 'child) (equal? (hash-ref data 'shown) v)) (hash-ref data 'child)]
    [else
     (define keep (and (property el 'keep?) (hash-ref! data 'kept make-hash)))
     (define k (if keep (hash-ref! keep v (lambda () ((property el 'make) v))) ((property el 'make) v)))
     (unless (element? k)
       (raise-result-error 'signal-view "element?" k))
     (hash-set! data 'shown v)
     (hash-set! data 'child k)
     (set-children! el (list k))
     k]))

(define-element signal-view
  #:properties (properties [value #f measure accessibility]
                 [make (lambda (v) (raise-argument-error 'signal-view "#:make" v)) measure
                       #:contract (procedure-arity-includes/c 1)]
                 [keep? #f #:contract boolean?])
  #:intrinsic (lambda (el) (intrinsic-size (signal-view-child el)))
  #:layout (lambda (el c)
             (define k (signal-view-child el))
             (define s (layout-child! k c))
             (place-child! k 0 0)
             s))
