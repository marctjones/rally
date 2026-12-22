#lang racket/base
;; The program that runs in a place of its own for the gallery's page of views as data (described.rkt). It loads
;; nothing that draws: it sends descriptions and gets events.
(require racket/contract/base racket/match racket/place "../../description.rkt")
(provide (contract-out [main (-> place-channel? any)]))

(define (view pressed worked)
  (column/data #:gap 8
    (row/data #:gap 6
              (button/data "Press" #:key 'press #:action 'press)
              (button/data "Work for a second" #:key 'work #:action 'work))
    (text/data (format "Pressed ~a times" pressed) #:key 'pressed)
    (text/data (format "Worked ~a times" worked) #:key 'worked)))

(define (work!)
  (define end (+ (current-inexact-milliseconds) 1000))
  (let loop () (when (< (current-inexact-milliseconds) end) (loop))))

(define (main ch)
  (let loop ([pressed 0] [worked 0])
    (place-channel-put ch (view pressed worked))
    (match (place-channel-get ch)
      [(view-event 'press _ _) (loop (add1 pressed) worked)]
      [(view-event 'work _ _) (work!) (loop pressed (add1 worked))]
      [_ (loop pressed worked)])))
