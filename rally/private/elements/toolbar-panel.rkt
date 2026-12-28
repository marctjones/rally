#lang racket/base
;; What a toolbar is laid out by (layer 4; rally #322): a stack whose last actions leave it when it is too short for them.
;; It is internal: controls/toolbar.rkt makes the children, and says what each was made of.
;;
;; A toolbar is laid out as a stack is. Of one that is shorter than its controls, the last actions leave it for the menu
;; of a button at its end, with the dividers that no longer divide anything. A control that is an element has no form in a
;; menu and stays. The dividers and the buttons that may leave are the toolbar's own, so whether one is visible is the
;; toolbar's to say: it says so once the layout that found out is done, and is laid out again.
(require "../base/contract.rkt" racket/list "../base/geom.rkt" "../tree/element.rkt" "../mechanisms/layout.rkt"
         (only-in "../runtime/element-services.rkt" element-root-of element-after-layout! root-focus! root-focused))
(provide toolbar-panel toolbar-panel-type
         (contract-out
          [toolbar-panel? (-> any/c boolean?)]
          ;; what may leave: each such child -> its item in a menu, or 'separator; and the button for them
          [toolbar-panel-may-leave! (-> toolbar-panel? (hash/c element? any/c) element? void?)]
          [toolbar-panel-left (-> toolbar-panel? list?)]))

;; Each child that may leave -> the action, the submenu or 'separator it was made of.
(define (made-of el k) (hash-ref (element-datum el 'made-of (hasheq)) k #f))
(define (divider? el k) (eq? (made-of el k) 'separator))
(define (controls el) (remq (more-of el) (element-children el)))
(define (more-of el) (element-datum el 'more #f))

;; ks without the dividers that stand first, last or beside another; divider? says which are.
(define (dividing ks divider?)
  (define (without-first ks) (dropf ks divider?))
  (let next ([ks (without-first ks)])
    (define-values (group rest) (splitf-at ks (lambda (k) (not (divider? k)))))
    (define after (without-first rest))
    (cond [(null? after) group] [else (append group (cons (car rest) (next after)))])))

(define (along el s) (if (eq? (property el 'orientation) 'vertical) (size-h s) (size-w s)))
;; The least room k takes along the bar.
(define (least el k)
  (define v? (eq? (property el 'orientation) 'vertical))
  (cond [(positive? (property k 'grow)) (or (and (not v?) (min-content-width k)) (property k (if v? 'min-height 'min-width)))]
        [else (or (and (not v?) (min-content-width k)) (along el (natural-size k)))]))
(define (length-of el ks)
  (+ (* 2 (property el 'padding)) (* (property el 'gap) (max 0 (sub1 (length ks)))) (for/sum ([k (in-list ks)]) (least el k))))

;; The controls that stay in a bar with this much room: all, or as many actions, from the first, as leave room for the
;; button too, and every element.
(define (staying el room)
  (define all (controls el))
  (define (leaves? k) (and (made-of el k) (not (divider? el k))))
  (define more (more-of el))
  (cond
    [(<= (length-of el all) room) all]
    [else
     (let fewer ([n (sub1 (count leaves? all))])
       (define ks
         (for/fold ([kept '()] [n n] #:result (dividing (reverse kept) (lambda (k) (divider? el k)))) ([k (in-list all)])
           (cond [(not (leaves? k)) (values (cons k kept) n)] [(positive? n) (values (cons k kept) (sub1 n))] [else (values kept n)])))
       (if (or (<= n 0) (<= (length-of el (append ks (list more))) room)) ks (fewer (sub1 n))))]))

(define (toolbar-layout el c)
  (define room (if (eq? (property el 'orientation) 'vertical) (constraints-max-h c) (constraints-max-w c)))
  (define more (more-of el))
  (when more
    (define in-bar? (and (memq more (element-children el)) #t))
    (define all (controls el))
    (cond
      ;; the button is measured once it is in the bar, where it has its style
      [(and (not in-bar?) (> (length-of el all) room)) (element-after-layout! el (lambda () (append-child! el more)))]
      [in-bar?
       (define stay (staying el room))
       (unless (equal? stay (filter element-visible? all)) (element-after-layout! el (lambda () (show-only! el stay))))]))
  ((element-type-layout stack-type) el c))
(define (show-only! el stay)
  (define all (controls el)) (define more (more-of el))
  (define r (element-root-of el))
  (define focused (and r (root-focused r)))
  (for ([k (in-list all)] #:when (made-of el k)) (set-property! k 'visible? (and (memq k stay) #t)))
  (define goes (cond [(equal? stay all) (remove-child! el more) more]
                     [else (findf (lambda (k) (eq? k focused)) (remq* stay all))]))
  ;; the focus stays in the bar
  (when (and goes (eq? goes focused))
    (root-focus! r (if (eq? goes more) (last (filter element-focusable? all)) more))))

;; What left, as the items of a menu.
(define (toolbar-panel-left el)
  (define gone (filter (lambda (k) (and (made-of el k) (or (divider? el k) (not (element-visible? k))))) (controls el)))
  (map (lambda (k) (made-of el k)) (dividing gone (lambda (k) (divider? el k)))))

;; Its natural size is with all of its controls in it, whichever show; it can be as narrow as what cannot leave it.
(define (toolbar-intrinsic el)
  (define ks (controls el))
  (define v? (eq? (property el 'orientation) 'vertical))
  (define pad (* 2 (property el 'padding)))
  (define sizes (map natural-size ks))
  (define main (+ pad (* (property el 'gap) (max 0 (sub1 (length ks)))) (for/sum ([s (in-list sizes)]) (along el s))))
  (define across (+ pad (for/fold ([m 0]) ([s (in-list sizes)]) (max m (if v? (size-w s) (size-h s))))))
  (if v? (size across main) (size main across)))
(define (toolbar-min-content el)
  (define more (more-of el))
  (cond [(or (not more) (eq? (property el 'orientation) 'vertical)) ((element-type-min-content stack-type) el)]
        [else (length-of el (append (dividing (filter (lambda (k) (or (not (made-of el k)) (divider? el k))) (controls el)) (lambda (k) (divider? el k)))
                                    (list more)))]))

(define-element toolbar-panel
  #:properties (type-properties stack-type)
  #:intrinsic toolbar-intrinsic
  #:min-content toolbar-min-content
  #:layout toolbar-layout
  #:role 'toolbar)

(define (toolbar-panel-may-leave! el items more)
  (hash-set! (element-data el) 'made-of items)
  (hash-set! (element-data el) 'more more))
