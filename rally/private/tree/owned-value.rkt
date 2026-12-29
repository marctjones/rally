#lang racket/base
;; What passes between the program and an owner's code, under a contract of which they are the two parties (layer 1; rally #667). An error then
;; blames the one that broke it, whichever side it shows on, and fault-owner (invoker.rkt) reads that.
;;
;;   (value-for-owner o contract v #:name n)     v, which the program gives o's code. That v is as it says is the program's to see to,
;;                                               and that v is used so is o's
;;   (value-from-owner o contract v #:name n)    v, which o's code gave the program: the other way round
;;
;; n: what an error calls the value.
(require "../base/contract.rkt" "fault.rkt" "owner.rkt")
(provide
 (contract-out
  [value-for-owner (->* (owner? contract? any/c) (#:name any/c) any)]
  [value-from-owner (->* (owner? contract? any/c) (#:name any/c) any)]))

(define (value-for-owner o c v #:name [name #f]) (contract c v the-program o name #f))
(define (value-from-owner o c v #:name [name #f]) (contract c v o the-program name #f))
