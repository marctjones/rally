#lang racket/base
;; The language for interfaces (rally/language, docs/LANGUAGE.md; rally #597): what is shown follows state, however it is read
(void (putenv "RALLY_HOST" "headless"))
(require "temp.rkt" rackunit "../rally/main.rkt" "../rally/test.rkt"
         (prefix-in loan: "../rally-demo/language/loan.rkt") (prefix-in tasks: "../rally-demo/language/tasks.rkt")
         (prefix-in first: "../rally-demo/language/tutorial-1.rkt") (prefix-in second: "../rally-demo/language/tutorial-2.rkt")
         (prefix-in third: "../rally-demo/language/tutorial-3.rkt") (only-in "language-tasks.rkt" test-tasks))
(module reading "../rally/language.rkt"
  (state n 0)
  (define (given n) (format "given: ~a" n))
  (define (read) (format "read: ~a" n))      ; what the trial of the language did not follow
  (window "Reading" #:width 200 #:height 200
    (column (text (given n)) (text (read)) (button "Add" #:action (lambda () (set! n (add1 n)))))))
(require (prefix-in reading: (submod "." reading)))
(define (says? w s) (pair? (find-all w #:name s)))
(define-syntax-rule (in-a-window (w open) body ...) (let ([w open]) body ... (window-close! w)))

(test-case "a loan"
  (in-a-window (w (loan:open-main-window))
    (check-true (says? w "189.0 a month"))
    (click! (find w #:role 'checkbox #:name "Fixed rate"))
    (check-true (says? w "184.0 a month"))
    (click! (find w #:role 'button #:name "Clear"))
    (check-true (says? w "Type a number"))
    (type! (find w #:name "Amount") "2000")
    (check-true (says? w "37.0 a month"))))
(test-case "tasks"
  (in-a-window (w (tasks:open-main-window))
    (for ([t '("Buy milk" "Call Ada")]) (type! (find w #:name "New task") t) (click! (find w #:role 'button #:name "Add")))
    (check-true (says? w "2 to do"))
    (click! (find w #:role 'checkbox #:name "Buy milk"))
    (check-true (says? w "1 to do"))
    (click! (find w #:name "Remove Call Ada"))
    (check-true (says? w "Nothing to do"))))
(test-case "a function that reads a state by itself is followed too"
  (in-a-window (w (reading:open-main-window))
    (click! (find w #:role 'button #:name "Add"))
    (check-true (says? w "given: 1"))
    (check-true (says? w "read: 1"))))
(test-case "the manual's first two programs"
  (in-a-window (w (first:open-main-window)) (check-true (says? w "Nothing to do")))
  (in-a-window (w (second:open-main-window))
    (check-equal? (length (find-all w #:role 'button #:name "Add" #:states '(disabled))) 1)
    (type! (find w #:name "New task") " Buy milk ")
    (click! (find w #:role 'button #:name "Add"))
    (check-true (says? w "1 to do, the last: Buy milk"))))
(test-tasks third:open-main-window)
