#lang racket/base
;; A Racket value as a tree that opens where a person opens it (rally #594): lists, vectors, hashes, sets, boxes, structs, syntax, exceptions and
;; signals show what is in them, and a contract is named where one is known.
;;
;;   (value-view (list 1 (hash 'a "b")))
;;   (value-view s)                  s a signal: what it holds, read again when it changes; what was open stays open
;;   (value-view v #:fields names)   names: a struct -> the names of its fields, or #f. A struct does not know them
;;   (value-view v #:inspector i)    structs are opened with this inspector's power; by default with the current one's
;;
;; It takes the other keywords of a tree but for the source's. Nothing of the program runs but what its values print with.
(require racket/contract/base "../rally/main.rkt" "../rally/element.rkt" "private/value-parts.rkt" "words.rkt")
(provide value-view)

(define-control value-view list-view-type #:without '(source)
  (properties [fields (lambda (_) #f) #:contract (takes/c (-> any/c (or/c #f (listof symbol?))))]
              [inspector #f #:contract (or/c #f inspector?)])
  (lambda (opts pass v)
    (define fields (hash-ref opts '#:fields))
    (define power (or (hash-ref opts '#:inspector) (current-inspector)))
    (define ((with-power f) n) (parameterize ([current-inspector power]) (f n)))
    ;; a new list each time, so that the tree reads the parts of a value that was changed in place too
    (define (tops v) (list (value-node #f v)))
    (pass tree (if (signal? v) (signal-map tops v #:equal? eq?) (tops v))
          (with-power (lambda (n) (node-parts n #:fields fields)))
          #:item-key node-key #:label (with-power node-text) #:detail (with-power node-kind) #:leaf? (with-power node-leaf?)
          #:name (kit-word 'value))))
