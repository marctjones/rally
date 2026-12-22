#lang racket/base
;; What the elements that edit text share for dragging it (layer 4; rally #248): the text field and the text view.
;;
;;   (text-drag data #:actions '(move copy) #:on-end proc)   a drag of data's text, with its beginning beside the pointer
;;   (dropped-text data)    the text to take from what is dropped, or #f: a drag with files is the application's
(require racket/contract/base "../drag.rkt" "../elements/text.rkt")
(provide (contract-out
          [text-drag (-> drag-data? #:actions (non-empty-listof drop-action/c) #:on-end (-> (or/c #f drop-action/c) any) drag?)]
          [dropped-text (-> drag-data? (or/c #f string?))]))

(define preview-length 40)
(define (text-drag data #:actions actions #:on-end on-end)
  (drag data #:actions actions #:on-end on-end #:preview (text (beginning (drag-data-text data)))))
(define (beginning s)
  (define line (regexp-replace* #px"\\s+" (substring s 0 (min (string-length s) (* 2 preview-length))) " "))
  (if (> (string-length line) preview-length) (string-append (substring line 0 preview-length) "\u2026") line))

(define (dropped-text data)
  (define s (drag-data-text data))
  (and s (null? (drag-data-files data)) (not (string=? s "")) s))
