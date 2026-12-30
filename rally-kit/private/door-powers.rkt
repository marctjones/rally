#lang racket/base
;; What a client of a door may be let in for, and how a question to the person says it (rally #649): for rally-kit/door-control.
;;
;;   (door-needs-more? operations)           whether a client that may only read is refused some of them (rally #670)
;;   (door-powers operations access)         four booleans: to use the windows, to do what the program offers without a question, to ask, and to read what
;;                                           the program gives besides its windows
;;   (door-power-words name operations access)   the same in words, to go on after "A program that you let in can", and that of the windows of the program name
(require racket/contract/base "../../rally/door.rkt" "../../rally/door-tools.rkt" (only-in "../../rally/private/base/door-own.rkt" window-access/c) "../words.rkt" racket/string)
(provide (contract-out [door-needs-more? (-> (listof door-operation?) boolean?)] [door-powers (-> (listof door-operation?) window-access/c any)] [door-power-words (-> string? (listof door-operation?) window-access/c string?)]))

(define (door-needs-more? operations)
  (for/or ([o (in-list operations)]) (not (eq? (door-tool-needs (door-operation-tool o)) 'read))))
(define (door-powers operations access)
  (define kinds (map (lambda (o) (door-tool-kind (door-operation-tool o))) operations))
  (values (eq? access 'act) (and (memq 'act kinds) #t) (and (memq 'ask kinds) #t) (and (memq 'read kinds) #t)))
(define (door-power-words name operations access)
  (define-values (presses? acts? asks? gives?) (door-powers operations access))
  (string-join (filter values (list (and access (kit-word 'can-read-windows name)) (and gives? (kit-word 'can-read-given)) (and presses? (kit-word 'can-press))
                                    (and acts? (kit-word 'can-do)) (and asks? (kit-word 'can-ask))))
               (kit-word 'and-can)))
