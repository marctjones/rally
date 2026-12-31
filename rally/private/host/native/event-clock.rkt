#lang racket/base
;; The system's time of an event as Rally counts time (layer 3): a window system gives ms since the machine started or some such, and
;; Rally's events have ms as current-inexact-milliseconds counts them.
;;
;;   (make-event-clock #:wraps-at n)     for one window system's times. n: where they begin at 0 again, or #f
;;   (event-clock-time! c stamp)         when the event with that stamp happened, no later than now
;;
;; How far the two are apart is learned: an event is heard after it happened, so the shortest way between its stamp and now is the nearest
;; to the truth. One that would be more than `longest` ago means that a clock was set or that the machine slept, and it is learned anew.
(require racket/contract/base)
(provide (contract-out
          [event-clock? (-> any/c boolean?)]
          [make-event-clock (->* () (#:wraps-at (or/c #f exact-positive-integer?) #:now (-> real?)) event-clock?)])
         event-clock-time!)      ; called for each event, by the hosts only

(struct event-clock (wraps-at now [apart #:mutable] [last #:mutable] [turns #:mutable]))
(define (make-event-clock #:wraps-at [wraps-at #f] #:now [now current-inexact-milliseconds]) (event-clock wraps-at now #f 0 0))
(define longest 5000)     ; ms

(define (event-clock-time! c stamp)
  (define n (event-clock-wraps-at c))
  ;; events may come a little out of order, so only a long way back is a new turn
  (when (and n (> (- (event-clock-last c) stamp) (/ n 2))) (set-event-clock-turns! c (add1 (event-clock-turns c))))
  (set-event-clock-last! c stamp)
  (define at (if n (+ stamp (* n (event-clock-turns c))) stamp))
  (define now ((event-clock-now c)))
  (define apart (- now at))
  (define known (event-clock-apart c))
  (unless (and known (<= known apart (+ known longest))) (set-event-clock-apart! c apart))
  (+ at (event-clock-apart c)))

(module+ test
  (require rackunit)
  (define now 0)
  (define (clock [n #f]) (make-event-clock #:wraps-at n #:now (lambda () now)))
  (define (heard c stamp at) (set! now at) (event-clock-time! c stamp))
  (test-case "events that waited keep the time between them"
    (define c (clock))
    (check-equal? (heard c 100 1000100) 1000100)
    (check-equal? (list (heard c 110 1000200) (heard c 120 1000200) (heard c 130 1000201)) '(1000110 1000120 1000130)))
  (test-case "the first was heard late: the next that is heard sooner corrects it"
    (define c (clock))
    (heard c 100 1000150)
    (check-equal? (heard c 200 1000201) 1000201)
    (check-equal? (heard c 210 1000230) 1000211))
  (test-case "a clock that was set, either way, is learned anew"
    (define c (clock))
    (heard c 100 1000100)
    (check-equal? (heard c 200 9000000) 9000000)
    (check-equal? (heard c 300 500) 500))
  (test-case "times that begin at 0 again go on, also with one from before after that"
    (define c (clock 1000))
    (heard c 990 5000)
    (check-equal? (heard c 10 5020) 5020)
    (check-equal? (heard c 30 5100) 5040)))
