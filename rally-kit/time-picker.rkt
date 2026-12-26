#lang racket/base
;; A time picker (#589): hour and minute, shown as the person's locale writes a time.
;;
;;   (time-picker #:name "Starts" #:value at #:on-change (lambda (d) (signal-set! at d)))
;;
;; A time is a racket/base date, of which the hour, the minute and the second count; the day is kept as it was given.
(require racket/contract/base racket/math "../rally/main.rkt" "../rally/element.rkt" "words.rkt" "private/parts.rkt")
(provide time-picker)

(define (with-time d hour minute)
  (date (date-second d) minute hour (date-day d) (date-month d) (date-year d)
        (date-week-day d) (date-year-day d) (date-dst? d) (date-time-zone-offset d)))

(define-control time-picker stack-type #:without '(orientation gap padding align)
  (properties [value #f #:contract (or/c #f date? signal?)]
              [on-change #f #:contract (or/c #f (takes/c (-> date? any)))]
              [name #f #:contract (or/c #f string?)])
  (lambda (opts pass)
    (define-values (current choose!) (choosing (hash-ref opts '#:value) (hash-ref opts '#:on-change)))
    (define name (hash-ref opts '#:name))
    (define (now) (or (signal-peek current) (seconds->date (current-seconds))))
    (define shown (signal-map (lambda (d) (if d (format-time d 'short) (kit-word 'choose-time))) current))
    (define (set-hour! n) (define d (now)) (choose! (with-time d (exact-round n) (date-minute d))))
    (define (set-minute! n) (define d (now)) (choose! (with-time d (date-hour d) (exact-round n))))
    (pass row #:gap 8 #:align 'center #:role 'group #:name (or name (kit-word 'time))
          (text shown #:key 'shown)
          (number-field (signal-map (lambda (d) (if d (date-hour d) 0)) current)
                        #:name (kit-word 'hour) #:min 0 #:max 23 #:on-change set-hour!)
          (text ":")
          (number-field (signal-map (lambda (d) (if d (date-minute d) 0)) current)
                        #:name (kit-word 'minute) #:min 0 #:max 59 #:on-change set-minute!))))
