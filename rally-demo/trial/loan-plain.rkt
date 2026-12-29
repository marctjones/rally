#lang racket/base
;; What a loan costs each month
(require racket/string "../../rally/main.rkt")
(provide open-window*)
(define (monthly sum years rate)
  (define r (/ rate 1200.0))
  (/ (* sum r) (- 1 (expt (+ 1 r) (* -12 years)))))

(define (open-window*)
  (define amount (signal "10000"))
  (define years (signal 5))
  (define fixed? (signal #t))
  (define sum (signal-map (lambda (s) (string->number (string-trim s))) amount))
  (define cost
    (signal-map (lambda (sum years fixed?)
                  (if sum
                      (format "~a a month" (round (monthly sum years (if fixed? 5 4))))
                      "Type a number"))
                sum years fixed?))
  (open-window
   (column #:padding 12 #:gap 8
           (text-field amount #:name "Amount" #:on-change (lambda (v) (signal-set! amount v)))
           (text (signal-map (lambda (n) (format "Years: ~a" (inexact->exact (round n)))) years))
           (slider #:value years #:min 1 #:max 30 #:step 1 #:name "Years" #:on-change (lambda (v) (signal-set! years v)))
           (checkbox "Fixed rate" #:checked? fixed? #:on-change (lambda (v) (signal-set! fixed? v)))
           (text cost)
           (button "Clear" #:enabled? (signal-map (lambda (s) (not (string=? s ""))) amount) #:action (lambda () (signal-set! amount ""))))
   #:title "Loan" #:width 360 #:height 260))
(module+ main (void (open-window*)) (wait-for-windows))
