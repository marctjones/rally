#lang rally
;; What the gallery's page of the language shows, and the text that it shows beside it (language.rkt)
(provide loan)
(define (monthly sum years rate)
  (define r (/ rate 1200.0))
  (/ (* sum r) (- 1 (expt (+ 1 r) (* -12 years)))))

(part (loan)
  (state amount "10000")
  (state years 5)
  (state fixed? #t)
  (derived sum (string->number (string-trim amount)))
  (column #:gap 8
    (text-field amount #:name "Amount" #:key 'amount)
    (text (format "Years: ~a" (inexact->exact (round years))))
    (slider #:value years #:min 1 #:max 30 #:step 1 #:name "Years" #:key 'years)
    (checkbox "Fixed rate" #:checked? fixed? #:key 'fixed)
    (text (if sum
              (format "~a a month" (round (monthly sum years (if fixed? 5 4))))
              "Type a number")
          #:key 'cost)
    (button "Clear" #:key 'clear #:enabled? (not (string=? amount "")) #:action (lambda () (set! amount "")))))
