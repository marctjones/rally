#lang racket/base
;; A field of several lines (layer 4; rally #302): a text view over a string, with the look of a text field.
;;
;;   (text-area note #:name "Note" #:lines 4 #:on-change (lambda (s) (signal-set! note s)))
;;
;; It takes every keyword of a text view but its document and #:change. The value is a string or a signal of one, and #:on-change gets
;; strings. While the value is the text that is there, as when a caller stores what was reported, the document stays,
;; with its caret and its undo; another value is a new document, with nothing to undo.
(require "../base/contract.rkt"
         "../tree/element.rkt" "../tree/signal.rkt" "../base/text-lib.rkt" "../elements/text-view.rkt" "../paint-kit/base.rkt")
(provide text-area
         (contract-out [text-area-text (-> text-view? string?)]))

(define-control text-area text-view-type #:without '(change)
  (properties [on-change #f #:contract (or/c #f (takes/c (-> string? any)))])
  (lambda (opts pass [value ""])
    (define on-change (hash-ref opts '#:on-change))
    (define held (text-document (if (signal? value) (signal-peek value) value)))
    (define (document-for s)
      (unless (string=? s (editor-state-string held)) (set! held (text-document s)))
      held)
    (pass text-view (if (signal? value) (signal-map document-for value #:equal? eq?) held)
          #:style-class 'field #:lines 4
          #:on-change (lambda (new tr)
                        (define before (editor-state-string (transaction-start tr)))
                        (define s (editor-state-string new))
                        (set! held new)
                        (when (and on-change (not (string=? s before))) (on-change s))))))
(define (text-area-text el) (editor-state-string (text-view-document el)))
