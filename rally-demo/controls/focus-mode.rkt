#lang racket/base
;; Focus mode (#362): one pane of a dock, with the others out of the way or dimmed.
;;
;;   (define alone (signal #f))      the pane to be alone with, or #f
;;   (dock #:layout (signal-map (lambda (l id) (if id (dock-solo l id) l)) layout alone)
;;         #:on-edit (lambda (e)
;;                     (signal-update! layout (lambda (l) ((if (signal-peek alone) dock-solo-apply dock-apply) l e))))
;;         ...)
;;
;; The application keeps the whole layout all the time, so what leaving focus mode brings back is as it was.
;;
;;   (dimmed #:dimmed? away? pane ...)   a column that is grey and faint while it holds, for panes that stay in view
;;
;; Made of Rally's public names alone (rally #635): a program that wants it copies this file.
(require racket/contract/base "../../rally/main.rkt" "../../rally/dock.rkt" "../../rally/draw.rkt" "../../rally/element.rkt")
(provide dimmed
         (contract-out
          [dock-solo (-> dock-layout? (not/c #f) dock-layout?)]
          [dock-solo-apply (-> dock-layout? dock-edit? dock-layout?)]))

;; The layout with this pane alone. The others are in a side panel that is closed: a dock keeps a pane, with its scroll and its
;; caret, for as long as the pane is in its layout. A layout without the pane is as it was.
(define (dock-solo l pane)
  (cond
    [(dock-find l pane)
     (define others (remove pane (dock-panes l)))
     (define middle (dock-tabs (list pane)))
     (if (null? others) (dock-layout middle) (dock-layout middle (dock-side 'bottom (dock-tabs others) #:open? #f)))]
    [else l]))

;; l, the whole layout, after an edit made while one pane of it is alone. Closing the pane counts. A place in the layout
;; with one pane is none in the whole one, so moving and splitting change nothing.
(define (dock-solo-apply l e) (if (or (dock-close-edit? e) (dock-select-edit? e)) (dock-apply l e) l))

(define away (list (saturate-filter 0.3) (fade-filter 0.4)))
(define-control dimmed stack-type #:without '(orientation effects)
  (properties [dimmed? #t #:contract boolean?])
  (lambda (opts pass . children)
    (define given (hash-ref opts '#:dimmed?))
    (define (effects-when on?) (and on? away))
    (pass column #:effects (if (signal? given) (signal-map effects-when given) (effects-when given)) children)))
