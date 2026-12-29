#lang racket/base
;; A switch that turns on only once the person has said yes to the system's alert, which says what it means. No program can say yes in its
;; place: the alert is not in the application's windows, so a door does not show it.
;;
;;   (asked-switch label on? #:windows ws #:message m #:detail d #:yes "Turn On" #:turn proc)   on?: the signal it shows; (turn #t) when the person
;;                                                                                said yes, (turn #f) at once
;;   (ask windows message detail buttons default answered #:until)   over the window of these in use; answered gets the button's index, or #f
(require racket/contract/base "../../rally/main.rkt" "../../rally/element.rkt" "../words.rkt")
(provide
 (contract-out
  [asked-switch (-> string? signal? #:windows (-> (listof window?)) #:message string? #:detail string? #:yes string? #:turn (-> boolean? any) element?)]
  [ask (->* ((listof window?) string? string? (listof string?) exact-nonnegative-integer? (-> (or/c #f exact-nonnegative-integer?) any)) (#:until (or/c #f signal? evt?)) any)]))

(define (ask windows message detail buttons default answered #:until [until #f])
  (define open (filter (lambda (w) (not (window-closed? w))) windows))
  (define over (or (for/first ([w (in-list open)] #:when (window-active? w)) w) (and (pair? open) (car open))))
  (ask-choice over message buttons answered #:detail detail #:default default #:until until))

(define (asked-switch label on? #:windows windows #:message message #:detail detail #:yes yes #:turn turn)
  (define asking? #f)
  (door-read-only
   (switch label #:checked? on?
           #:on-change (lambda (wanted?)
                         (cond
                           [(not wanted?) (turn #f)]
                           [(not asking?)
                            (set! asking? #t)
                            (ask (windows) message detail (list yes (kit-word 'cancel)) 1
                                 (lambda (answer) (set! asking? #f) (when (eqv? answer 0) (turn #t))))])))))
