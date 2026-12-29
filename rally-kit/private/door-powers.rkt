#lang racket/base
;; What a client of a door may be let in for, and how a question to the person says it (rally #649): for rally-kit/door-control.
;;
;;   (door-needs-more? operations)           whether a client that may only read is refused some of them (rally #670)
;;   (door-powers operations without)        four booleans: to use the windows, to do what the program offers without a question, to ask, and to read what
;;                                           the program gives besides its windows
;;   (door-power-words operations without)   the same in words, to go on after "... except passwords"
(require racket/contract/base "../../rally/door.rkt" "../../rally/door-tools.rkt" "../words.rkt")
(define powers/c (-> (listof door-operation?) (listof string?) any))
(provide (contract-out [door-needs-more? (-> (listof door-operation?) boolean?)] [door-powers powers/c] [door-power-words powers/c]))

(define (door-needs-more? operations)
  (for/or ([o (in-list operations)]) (not (eq? (door-tool-needs (door-operation-tool o)) 'read))))
(define (door-powers operations without)
  (define kinds (map (lambda (o) (door-tool-kind (door-operation-tool o))) operations))
  (values (not (member "act" without)) (and (memq 'act kinds) #t) (and (memq 'ask kinds) #t) (and (memq 'read kinds) #t)))
(define (door-power-words operations without)
  (define-values (presses? acts? asks? gives?) (door-powers operations without))
  (string-append (if gives? (kit-word 'and-give) "") (if presses? (kit-word 'and-press) "") (if acts? (kit-word 'and-do) "") (if asks? (kit-word 'and-ask) "")))
