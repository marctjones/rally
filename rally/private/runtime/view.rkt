#lang racket/base
;; Function views (layer 3; design §7): a view is a procedure from signals to elements, and a
;; list that changes is reconciled by key, so an element whose item stays keeps its state (focus,
;; a field's caret, scroll) while others come and go, and one whose item changed hands it on.
;;
;;   (keyed-children! parent items-signal #:key key #:make make)
;;       parent's children follow items-signal (a signal list): (key item) names each item's
;;       element, (make item) builds the element for an item it has not seen. Kept elements are
;;       reordered, not rebuilt. An item that is not equal? to the last one of its key is made again: the
;;       new element takes the old one's place, and what the person did there, with the focus. When make gives
;;       inputs (element.rkt), the old element stays and is brought up to date in what differs. A list equal?
;;       to the last one is no work.
;;   elements/signal-view.rkt's keyed-view is the usual way to use it.
;;
;; An element's properties bind to signals by being given one (element.rkt), so components are
;; ordinary closures: (define (name-row name-sig) (row (text name-sig) ...)).
(require "../base/contract.rkt" racket/list "../tree/element.rkt" "../tree/signal.rkt" "../tree/invoker.rkt" "../mechanisms/layout.rkt"
         (only-in "element-services.rkt" element-root-of root-focused root-focus!))
(provide (contract-out
          [keyed-children! (->* (element? signal? #:make (-> any/c any/c)) (#:key (-> any/c any/c)) any)]))   ; what make gives is looked at below

(define (keyed-children! parent items #:key [key values] #:make make)
  (define by-key (make-hash))                  ; key -> element
  (define item-of (make-hash))                 ; key -> the item its element was last made from
  (define shown #f)                            ; the last list
  (define (reconcile! lst)
    (define before shown)
    (set! shown #f)                            ; where make raises, some are made and in no place yet: then the next list is gone through in whole
    (unless (and before (update-in-place! before lst)) (reconcile-changed! lst))
    (set! shown lst))
  ;; Where the same keys stand in the same order, as after a change inside an item, only the elements of the items that
  ;; changed are looked at. -> whether that was all there is to do
  (define (update-in-place! before lst)
    (define changed       ; (cons item key) each, or #f: other keys, or another order
      (let loop ([a before] [b lst] [changed '()])
        (cond [(eq? a b) changed]
              [(not (and (pair? a) (pair? b))) #f]
              [(equal? (car a) (car b)) (loop (cdr a) (cdr b) changed)]
              [else (define k (key (car b)))
                    (and (equal? (key (car a)) k) (loop (cdr a) (cdr b) (cons (cons (car b) k) changed)))])))
    (and changed
         (for/fold ([same? #t]) ([c (in-list (reverse changed))])
           (define-values (item k) (values (car c) (cdr c)))
           (define was (hash-ref by-key k #f))
           (define el (element-for item k was))
           (hash-set! item-of k item)
           (hash-set! by-key k el)
           (and same? (eq? el was)))))
  ;; the element for item, whose key is k: the one it has (was), brought up to date, or a new one
  (define (element-for item k was)
    (cond
      [(and was (equal? item (hash-ref item-of k))) was]
      [else
       (define v (make item))
       (unless (or (element? v) (inputs? v))
         (raise-arguments-error 'keyed-view "#:make did not give an element or inputs" "item" item "it gave" v))
       (cond [(and was (inputs? v) (element-inputs was)) (update-element! was (inputs-with-key v k))]
             [else
              (define new (if (element? v) v (inputs->element (inputs-with-key v k))))
              (set-element-key! new k)
              (when (and was (not (eq? new was))) (hand-on! was new))
              new])]))
  ;; what the person did to the old one, and the focus, before the new one is in its place
  (define (hand-on! was new)
    (define r (element-root-of parent))
    (define focused (and r (root-focused r)))
    (carry-state! was new (lambda (from to) (when (and focused (eq? from focused)) (root-focus! r to)))))
  (define (reconcile-changed! lst)
    (define keys (map key lst))
    (when (check-duplicates keys)
      (raise-arguments-error 'keyed-children! "keys must be unique" "keys" keys))
    (define kids
      (for/list ([item (in-list lst)] [k (in-list keys)])
        (define el (element-for item k (hash-ref by-key k #f)))
        (hash-set! by-key k el)
        (hash-set! item-of k item)
        el))
    (define now (for/hash ([k (in-list keys)]) (values k #t)))
    (for ([k (in-list (hash-keys by-key))] #:unless (hash-ref now k #f)) (hash-remove! by-key k) (hash-remove! item-of k))
    (set-children! parent kids))
  ;; it follows the list by itself, so a computed signal that makes this does not follow it too, and make all of it again
  (reconcile! (signal-peek items))
  ;; the list is followed while parent is in a root, and caught up with as it joins one
  (define wb (make-weak-box parent))
  ;; the closure holds parent only through reconcile!, so it must not be kept by a signal that
  ;; outlives parent: the observer reaches it through parent's own data
  (hash-set! (element-data parent) 'reconcile reconcile!)
  (define (follow! lst)
    (define p (weak-box-value wb))
    (if p ((hash-ref (element-data p) 'reconcile) lst) signal-drop))
  (link! parent 'children
         (lambda ()
           (begin0 (signal-observe-weakly! items follow!)
                   (invoke-callback #:element parent #:name 'items (lambda () (follow! (signal-peek items)))))))
  parent)
