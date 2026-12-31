#lang racket/base
;; split-pane (layer 4): two panes and a divider between them, a split-view (split-view.rkt) for the case where one size says it
;; all. The first pane has the position's size, the second the rest; right to left, the first pane is on the right.
;;
;;   (split-pane side-panel editor #:position 240 #:min 120 #:max 600 #:on-change (lambda (pos) ...))
;;   (split-pane top bottom #:orientation 'vertical)
;;
;; #:position is a number, and then the split keeps its own, or a signal of one. A first pane that is not visible (#:visible? #f, a
;; signal to show and hide a side panel) takes no room and has no divider: the second pane fills the split, as if the first were not
;; there. A double click on the divider brings the first position back. #:name is the divider's.
(require "../base/contract.rkt" "../tree/element.rkt" "../tree/signal.rkt" "../mechanisms/layout.rkt" "../mechanisms/split-sizes.rkt" "split-view.rkt" "../paint-kit/base.rkt")
(provide split-pane
         (contract-out
          [split-pane? (-> any/c boolean?)]
          [split-pane-position (-> split-pane? real?)]))

(define-control split-pane split-view-type #:without '(value on-collapse panes divider-name)
  (properties [position 240 #:contract (>=/c 0)] [min 0 #:contract (>=/c 0)] [max +inf.0 #:contract (>=/c 0)]
              [on-change #f #:contract (or/c #f (takes/c (-> real? any)))]
              [name #f #:contract (or/c #f string?)])
  (lambda (opts pass first-pane second-pane)
    (define given (hash-ref opts '#:position))
    (define position (if (signal? given) given (signal given)))
    (define declared (signal-peek position))
    (define low+high (list (hash-ref opts '#:min) (hash-ref opts '#:max)))
    (define (panes low high) (list (pane 'first declared low (if (< high low) low high) #f #f) (pane 'second (fr 1) 0 +inf.0 #f #f)))
    (define el
      (pass split-view #:value (signal-map (lambda (p) (hash 'first p)) position)
            #:panes (if (ormap signal? low+high)
                        (apply signal-map panes (for/list ([v (in-list low+high)]) (if (signal? v) v (signal v))))
                        (apply panes low+high))
            #:divider-name (hash-ref opts '#:name)
            #:on-change (let ([on-change (hash-ref opts '#:on-change)])
                          (lambda (sizes)
                            (define p (hash-ref sizes 'first))
                            (unless (signal? given) (signal-set! position p))
                            (when on-change (on-change p))))
            first-pane second-pane))
    (unless (signal? given) (own-signal! el 'position position))
    el))
(define (split-pane? v) (control? v 'split-pane))
(define (split-pane-position el) (split-view-points el 'first))
