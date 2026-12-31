#lang racket/base
;; A time picker (#589): hour and minute, as the person's locale writes a time: hours from 0 to 23, or from 1 to 12 with a
;; choice of AM and PM (#636).
;;
;;   (time-picker #:name "Starts" #:value at #:on-change (lambda (d) (signal-set! at d)))
;;
;; A time is a racket/base date, of which the hour, the minute and the second count; the day is kept as it was given.
(require racket/contract/base racket/math racket/string "../rally/main.rkt" "../rally/element.rkt" "segmented.rkt" "words.rkt" "private/parts.rkt")
(provide time-picker)

(define (with-time d hour minute)
  (date (date-second d) minute hour (date-day d) (date-month d) (date-year d)
        (date-week-day d) (date-year-day d) (date-dst? d) (date-time-zone-offset d)))

;; The words for before and after noon where the locale counts the hours twice to 12, or #f; and whether they stand before the time.
;; Read from the times themselves: three at night and in the afternoon then have the same digits.
(define (halves-of-day)
  (define (at hour) (format-time (date 0 0 hour 1 1 2026 4 0 #f 0) 'short))
  (define (digits s) (regexp-replace* #px"\\P{Nd}+" s " "))
  (define clock #px"\\p{Nd}+(?:\\P{Nd}+\\p{Nd}+)*")
  (define (word s) (string-trim (regexp-replace clock s "") #px"(?:\\s|\\p{Z}|\\p{Cf})+"))
  (define twice? (equal? (string-trim (digits (at 3))) (string-trim (digits (at 15)))))
  (values (and twice? (list (word (at 9)) (word (at 15))))
          (and twice? (positive? (caar (regexp-match-positions clock (at 9)))))))

(define-control time-picker stack-type #:without '(orientation gap padding align)
  (properties [value #f #:contract (or/c #f date? signal?)]
              [on-change #f #:contract (or/c #f (takes/c (-> date? any)))]
              [name #f #:contract (or/c #f string?)])
  (lambda (opts pass)
    (define-values (current choose!) (choosing (hash-ref opts '#:value) (hash-ref opts '#:on-change)))
    (define name (hash-ref opts '#:name))
    (define (now) (or (signal-peek current) (seconds->date (current-seconds))))
    (define shown (signal-map (lambda (d) (if d (format-time d 'short) (kit-word 'choose-time))) current))
    (define-values (halves before?) (halves-of-day))
    (define (hour-of d) (if d (date-hour d) 0))
    (define (half-of d) (quotient (hour-of d) 12))
    (define (hour-shown d) (if halves (add1 (modulo (sub1 (hour-of d)) 12)) (hour-of d)))
    (define (put-hour! d hour) (choose! (with-time d hour (date-minute d))))
    (define (set-hour! n)
      (define d (now))
      (put-hour! d (if halves (+ (modulo (exact-round n) 12) (* 12 (half-of d))) (exact-round n))))
    (define (set-half! i) (define d (now)) (put-hour! d (+ (modulo (date-hour d) 12) (* 12 i))))
    (define half
      (and halves
           (segmented '(0 1) #:label (lambda (i) (list-ref halves i)) #:key 'half #:name (string-join halves "/") #:selected (signal-map half-of current) #:on-change set-half!)))
    (define (set-minute! n) (define d (now)) (choose! (with-time d (date-hour d) (exact-round n))))
    (pass row #:gap 8 #:align 'center #:role 'time-field #:name (or name (kit-word 'time))
          (text shown #:key 'shown)
          (and before? half)
          (number-field (signal-map hour-shown current)
                        #:name (kit-word 'hour) #:width 72 #:min (if halves 1 0) #:max (if halves 12 23) #:on-change set-hour!)
          (text ":")
          (number-field (signal-map (lambda (d) (if d (date-minute d) 0)) current)
                        #:name (kit-word 'minute) #:width 72 #:min 0 #:max 59 #:on-change set-minute!)
          (and (not before?) half))))
