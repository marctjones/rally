#lang racket/base
;; Function views (layer 3; design §7): a view is a procedure from signals to elements, and a
;; list that changes is reconciled by key, so an element whose item stays keeps its state (focus,
;; a field's caret, scroll) while others come and go.
;;
;;   (keyed-children! parent items-signal #:key key #:make make)
;;       parent's children follow items-signal (a signal list): (key item) names each item's
;;       element, (make item) builds the element for an item it has not seen. Kept elements are
;;       reordered, not rebuilt.
;;   (view-list items-signal #:key key #:make make [#:container stack] kw ...)
;;       a container (a stack by default, given kw ...) whose children follow items-signal
;;
;; An element's properties bind to signals by being given one (element.rkt), so components are
;; ordinary closures: (define (name-row name-sig) (stack #:orientation 'horizontal (label name-sig) ...)).
(require racket/list "element.rkt" "signal.rkt" "layout.rkt")
(provide keyed-children! view-list)

(define (keyed-children! parent items #:key [key values] #:make make)
  (define by-key (make-hash))                  ; key -> element
  (define (reconcile! lst)
    (define keys (map key lst))
    (unless (= (length (remove-duplicates keys)) (length keys))
      (raise-arguments-error 'keyed-children! "keys must be unique" "keys" keys))
    (define kids
      (for/list ([item (in-list lst)] [k (in-list keys)])
        (or (hash-ref by-key k #f)
            (let ([el (make item)]) (set-element-key! el k) (hash-set! by-key k el) el))))
    (for ([k (in-list (hash-keys by-key))] #:unless (member k keys)) (hash-remove! by-key k))
    (set-children! parent kids))
  (reconcile! (signal-ref items))
  (define wb (make-weak-box parent))
  (signal-observe! items (lambda (lst) (when (weak-box-value wb) (reconcile! lst))))
  parent)

(define view-list
  (make-keyword-procedure
   (lambda (kws vals items)
     (define pairs (map cons kws vals))
     (define (take-kw k d) (cond [(assq k pairs) => cdr] [else d]))
     (define key (take-kw '#:key values))
     (define make (take-kw '#:make #f))
     (define container (take-kw '#:container stack))
     (define rest (filter (lambda (p) (not (memq (car p) '(#:key #:make #:container)))) pairs))
     (define parent (keyword-apply container (map car rest) (map cdr rest) '()))
     (keyed-children! parent items #:key key #:make make))))
