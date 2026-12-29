#lang racket/base
;; rally/forms, for a program (rally #595): controls/ask-record.rkt's dialog, for a window, a root, or an element.
(require "../base/contract.rkt" (only-in "../base/record.rkt" record-declaration?) (only-in "../base/words.rkt" word) (prefix-in r: "../controls/ask-record.rkt") "place.rkt")
(provide
 (contract-out
  [ask-for-record! (->* (place/c record-declaration? #:title string? #:on-answer (-> any/c any))
                        (#:start any/c #:done string? #:check (or/c #f (-> any/c (or/c #f string?))))
                        void?)]))
(define (ask-for-record! p d #:title title #:start [start #f] #:done [done (word 'ok)] #:check [check #f] #:on-answer on-answer)
  (r:ask-for-record! (root-of 'ask-for-record! p) d #:title title #:start start #:done done #:check check #:on-answer on-answer))
