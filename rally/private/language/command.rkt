#lang racket/base
;; What the language's (command ...) makes (syntax.rkt): a command of controls/commands.rkt. A program that has one requires this module.
;;
;;   (make-command id title run needs option ...)
;;   (asks name kind prompt option ...)     what it takes: a kind or a test is pointed at (need), one of rally/forms' values, as (text-value), is
;;                                          asked for in a dialog (value-need), and so is a record. A need is taken as it is
(require "../controls/commands.rkt" "../controls/ask-record.rkt" (only-in "../base/record.rkt" value-kind? record-declaration?))
(provide make-command asks)

(define make-command
  (make-keyword-procedure
   (lambda (keywords arguments id title run needs)
     (define all (sort (list* (cons '#:run run) (cons '#:takes needs) (map cons keywords arguments)) keyword<? #:key car))
     (keyword-apply command (map car all) (map cdr all) (list id title)))))
(define asks
  (make-keyword-procedure
   (lambda (keywords arguments name kind prompt)
     (cond [(need? kind) kind]
           [(value-kind? kind) (keyword-apply value-need keywords arguments (list name prompt kind))]
           [(record-declaration? kind) (keyword-apply record-need keywords arguments (list kind prompt))]
           [else (define-values (ks as) (if (memq '#:name keywords) (values keywords arguments) (with-name keywords arguments name)))
                 (keyword-apply need ks as (list kind prompt))]))))
(define (with-name keywords arguments name)
  (define all (sort (cons (cons '#:name name) (map cons keywords arguments)) keyword<? #:key car))
  (values (map car all) (map cdr all)))
