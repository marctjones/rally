#lang racket/base
;; What the Skia library holds for Rally, shaped text and pictures, let go of when nothing in Rally holds it (layer 0).
;;
;;   (keep id)     a value that stands for what the library gave the id
;;   (kept-id k)   the id, good while k is held
(require racket/contract/base "library.rkt")
(provide (contract-out [keep (-> exact-positive-integer? kept?)] [kept? (-> any/c boolean?)] [kept-id (-> kept? exact-positive-integer?)]))
(struct kept (id))
(define dropped (make-will-executor))
(define (forget-dropped!) (when (will-try-execute dropped #f) (forget-dropped!)))
(define (keep id)
  (forget-dropped!)
  (define k (kept id))
  (will-register dropped k (lambda (k) (rs-forget (kept-id k)) #t))
  k)
