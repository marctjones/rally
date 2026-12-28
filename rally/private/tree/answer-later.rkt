#lang racket/base
;; Work whose answer the interface thread is to have (layer 1; rally #445).
;;
;;   (answer-later work on-answer)   runs (work) on a thread of its own, and then (on-answer v) on the interface thread, at the host
;;                                   loop's next turn. What work raises is not caught: it is to give an answer always
(require "../base/contract.rkt" "signal.rkt")
(provide (contract-out [answer-later (-> (-> any/c) (-> any/c any) void?)]))

(define (answer-later work on-answer)
  (define answer (signal #f #:equal? eq?))
  (define stop (signal-observe! answer (lambda (b) (stop) (on-answer (unbox b)))))
  (void (thread (lambda () (signal-post! answer (box (work)))))))
