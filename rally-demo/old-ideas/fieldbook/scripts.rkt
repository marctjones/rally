#lang racket/base
;; Scripts in a fieldbook: the prompt of rally-kit over the commands that the menus have, and a few that only read. A script can do what these do
;; and no more: no file, no program, no network. It is off at each start, until the person turns it on and says yes to an alert.
;;
;;   (for ([r (records "Repairs" "Status is not Done")])
;;     (set-value r '("Repairs" "Hourly rate") "52"))
;;
;; Each book has a prompt of its own: a script that is run in a what-if changes that alone, and keeping it makes one step of all that it did.
(require racket/contract/base (only-in "../../../rally/main.rkt" window? signal signal-peek signal-set!) "../../../rally-kit/scripting.rkt" "book.rkt" "commands.rkt")
(provide (contract-out [book-scripting (-> book? (-> (listof window?)) scripting?)]))

(define allowed? (signal #f))                    ; since the start, by the person
(define made (make-ephemeron-hasheq))
(define (book-scripting b windows)
  (define (make)
    (make-scripting "Fieldbook" (append (reading-commands b) (book-commands b)) windows #:on? (signal-peek allowed?) #:on-change (lambda (on?) (signal-set! allowed? on?))))
  (hash-ref! made b make))
