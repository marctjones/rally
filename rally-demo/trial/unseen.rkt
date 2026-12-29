#lang rally-demo/trial/window
;; The trap of the trial: the second text does not change
(state n 0)
(define (given n) (format "given: ~a" n))
(define (read) (format "read: ~a" n))
(window "Unseen" #:width 200 #:height 200
  (column (text (given n)) (text (read)) (button "Add" #:action (lambda () (set! n (add1 n))))))
