#lang racket/base
;; What a text says when it stands for no value (layer 0; rally #139): a parser returns an `invalid`, with the message a person reads.
(require "contract.rkt")
(provide (contract-out [struct invalid ([message string?])]
                       [parse-with (-> (-> string? any/c) string? (-> string? any/c))]))
(struct invalid (message) #:transparent)
;; A parser from a procedure that answers #f for what it cannot read, as string->number does
(define ((parse-with proc message) s) (or (proc s) (invalid message)))
