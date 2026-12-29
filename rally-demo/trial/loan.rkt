#lang rally-demo/trial/window
;; What a loan costs each month
(state amount "10000")
(state years 5)
(state fixed? #t)
(derived sum (string->number (string-trim amount)))
(define (monthly sum years rate)
  (define r (/ rate 1200.0))
  (/ (* sum r) (- 1 (expt (+ 1 r) (* -12 years)))))

(window "Loan" #:width 360 #:height 260
  (column #:padding 12 #:gap 8
    (text-field amount #:name "Amount")
    (text (format "Years: ~a" (inexact->exact (round years))))
    (slider #:value years #:min 1 #:max 30 #:step 1 #:name "Years")
    (checkbox "Fixed rate" #:checked? fixed?)
    (text (if sum
              (format "~a a month" (round (monthly sum years (if fixed? 5 4))))
              "Type a number"))
    (button "Clear" #:enabled? (not (string=? amount "")) #:action (lambda () (set! amount "")))))
