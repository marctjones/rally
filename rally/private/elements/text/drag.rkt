#lang racket/base
;; Text dragged out of the view and dropped on it (rally #248).
(require "../../base/geom.rkt" "../../base/text-lib.rkt" "../../base/rich-text.rkt" "../../tree/element.rkt" "../../tree/drag.rkt" "../../mechanisms/text-view-state.rkt" "../../runtime/element-services.rkt"
         "../paste.rkt" "../text-drag.rkt" "state.rkt" "document.rkt" "geometry.rkt" "bar.rkt" "change.rkt")
(provide drags-at? drag-of drop-of)

(define (drags-at? el x y)
  (define s (view el))
  (define-values (at-x at-y) (values (unzoomed el x) (unzoomed el y)))
  ;; of several selections none is dragged: a press starts a new one
  (and (element-enabled? el) (not (text-view-state-preedit s)) (one-range? s) (< (view-selection-from s) (view-selection-to s))
       (not (on-bar? el x)) (not (gutter-column el x))
       (for/or ([r (in-list (range-bounds el (view-selection-from s) (view-selection-to s)))])
         (and (<= (rect-x r) at-x (rect-right r)) (<= (rect-y r) at-y) (< at-y (rect-bottom r))))))
(define (drag-of el x y)
  (and (text-state-pressed-on (state el))
       (let* ([s (view el)] [from (view-selection-from s)] [to (view-selection-to s)]
              [data (drag-data #:clip (styled-text->clip (document-slice (text-view-document el) from to)))])
         (set-text-state-pressed-on! (state el) #f)
         (set-text-state-dragged! (state el) (dragged data from to))
         (text-drag data #:actions (if (accepts? el (view-replace (context el) "" #:event 'drop)) '(move copy) '(copy))
                    #:on-end (lambda (action) (dragged-away! el action))))))
;; Whether the document would take tr: a text that is only read takes none, and its filters may refuse one.
(define (accepts? el tr) (and (not (property el 'read-only?)) (state-filter (transaction-start tr) tr) #t))
;; Elsewhere took it: what was moved goes, if it is still there as it was.
(define (dragged-away! el action)
  (define d (text-view-document el))   ; first, since it brings the range up to date
  (define g (text-state-dragged (state el)))
  (set-text-state-dragged! (state el) #f)
  (when (and g (eq? action 'move) (<= (dragged-from g) (dragged-to g))
             (string=? (drag-data-text (dragged-data g)) (styled-text->string (document-slice d (dragged-from g) (dragged-to g)))))
    (dispatch! el (view-replace (context el) "" #:from (dragged-from g) #:to (dragged-to g) #:event 'drop))))

(define (set-drop-at! el at)
  (unless (equal? at (text-state-drop-at (state el))) (set-text-state-drop-at! (state el) at) (invalidate! el '(paint))))
;; What e's drop would do: (values action position side transaction). The transaction is #f when the drop leaves the text
;; as it is, on the very text that is dragged. The action is #f when the view does not take it. That is known before the
;; drop, since what a source is told was moved it deletes. text: what goes in, where more than the plain text is known.
(define (drop-of-event el e [text #f])
  (define s (dropped-text (drop-event-data e)))
  (define action (and s (not (text-view-state-preedit (view el))) (drop-event-action e)))
  (cond
    [(not action) (values #f #f #f #f)]
    [else
     (define-values (p side) (position-at el (unzoomed el (drop-event-x e)) (unzoomed el (drop-event-y e))))
     (define g (text-state-dragged (state el)))
     (define own (and g (eq? (dragged-data g) (drop-event-data e)) (cons (dragged-from g) (dragged-to g))))
     (define moved (and own (eq? action 'move) own))
     (define idle? (and own (if moved (<= (car own) p (cdr own)) (< (car own) p (cdr own)))))
     (define tr (and (not idle?) (view-drop (context el) (cond [own (document-slice (text-view-document el) (car own) (cdr own))]   ; with all its properties
                                                                 [else (line-breaks-of (or text s))])
                                              p #:moved moved)))
     (if (if tr (accepts? el tr) (not (property el 'read-only?))) (values action p side tr) (values #f #f #f #f))]))
(define (drop-of el)
  (drop-target
   #:over (lambda (e)
            (define-values (action p side tr) (drop-of-event el e))
            (set-drop-at! el (and tr (cons p side)))
            action)
   #:on-leave (lambda () (set-drop-at! el #f))
   #:on-drop (lambda (e _action)
               (define r (element-root-of el))
               (when r (root-focus! r el))
               (define data (drop-event-data e))
               (define g (text-state-dragged (state el)))
               (define own? (and g (eq? (dragged-data g) data)))
               (define (drop! text)
                 (define-values (_a _p _s tr) (drop-of-event el e text))
                 (when own? (set-text-state-dragged! (state el) #f))   ; nothing is left for dragged-away!
                 (when tr (dispatch! el tr)))
               (if (and (property el 'styled?) (not own?))
                   (request-styled (lambda (forms on-answer) (request-drag-data data forms on-answer)) drop! #:rich? (rich-document? el))
                   (drop! #f)))))
