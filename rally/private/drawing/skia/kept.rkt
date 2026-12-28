#lang racket/base
;; What the Skia library holds for Rally, shaped text and pictures, let go of when nothing in Rally holds it (layer 0).
;;
;;   (keep id [bytes])   a value that stands for what the library gave the id. bytes: what that takes outside Racket's memory, which the
;;                       collector then counts: it sees a number and not the pixels behind it, and would let many pile up
;;   (kept-id k)   the id, good while k is held
(require "../../base/contract.rkt" "library.rkt")
(provide (contract-out [keep (->* (exact-positive-integer?) (exact-nonnegative-integer?) kept?)] [kept? (-> any/c boolean?)] [kept-id (-> kept? exact-positive-integer?)]))
(struct kept (id weight))
(define dropped (make-will-executor))
(define (forget-dropped!) (when (will-try-execute dropped #f) (forget-dropped!)))
(define (keep id [bytes 0])
  (forget-dropped!)
  (define k (kept id (and (positive? bytes) (make-phantom-bytes bytes))))
  (will-register dropped k (lambda (k) (rs-forget (kept-id k)) #t))
  k)
