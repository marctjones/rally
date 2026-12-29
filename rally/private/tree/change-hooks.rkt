#lang racket/base
;; Where signals and elements say what changes, for the record of a program that is being written (changes.rkt, rally #643). Without one each place
;; costs the test of a variable, and that only when something did change.
;;
;;   (in-step body ...)              what a change of a signal, or a transaction, does: all that comes of it is one step of the record
;;   (note-signal! s before after)   s took another value         (note-element! el what)   el changed for it: a property's name, or 'children
(provide in-step note-signal! note-element! set-change-hooks!)

(define around #f)         ; a procedure that is given a thunk, or #f
(define signal-hook #f)
(define element-hook #f)
(define (set-change-hooks! step signal element) (set! around step) (set! signal-hook signal) (set! element-hook element))

(define-syntax-rule (in-step body ...)
  (if around (around (lambda () body ...)) (let () body ...)))      ; written twice, so that no closure is made without a record
(define-syntax-rule (note-signal! s before after) (when signal-hook (signal-hook s before after)))
(define-syntax-rule (note-element! el what) (when element-hook (element-hook el what)))
