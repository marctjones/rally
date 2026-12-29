#lang racket/base
;; rally-kit's time picker as different locales write a time (rally #589, #636). Headless.
(require rackunit racket/list "../rally/main.rkt" "../rally/element.rkt" "../rally/test.rkt" "../rally-kit/time-picker.rkt")

(define (afternoon) (date 0 30 14 26 12 2026 0 0 #f 0))
;; Calls use with the headless window, the signal of the time, the hour's field and the buttons for the halves of the day
(define (with-picker locale use #:at [at (afternoon)])
  (parameterize ([current-format-locale locale])
    (define now (signal at))
    (define picker (time-picker #:name "Starts" #:value now #:on-change (lambda (d) (signal-set! now d))))
    (define hl (make-headless picker #:width 600 #:height 80 #:theme light-theme))
    (headless-frame! hl)
    (define all (element-descendants picker))
    (use hl now (number-field-text-field (findf number-field? all)) (filter (lambda (e) (eq? (property e 'role) 'radio-button)) all))))
(define (type-hour! hl field s)
  (root-focus! (headless-root hl) field)
  (headless-key! hl #\a #:mods (list (shortcut-mod)))
  (for ([c (in-string s)]) (headless-key! hl c)) (headless-key! hl 'enter) (headless-frame! hl))

(test-case "where a day has 24 hours, the hour is 0 to 23 and nothing else is asked"
  (with-picker "de-DE"
    (lambda (hl now hour halves)
      (check-equal? (text-field-text hour) "14")
      (check-equal? halves '())
      (type-hour! hl hour "23")
      (check-equal? (date-hour (signal-peek now)) 23))))

(test-case "where the hours go twice to 12, the half of the day is a choice, and the hour keeps it"
  (with-picker "en-US"
    (lambda (hl now hour halves)
      (check-equal? (map (lambda (b) (button-text b)) halves) '("AM" "PM"))
      (check-equal? (text-field-text hour) "2")
      (type-hour! hl hour "5")
      (check-equal? (date-hour (signal-peek now)) 17)
      (type-hour! hl hour "12")
      (check-equal? (date-hour (signal-peek now)) 12 "noon")
      (define b (element-absolute-bounds (first halves)))
      (headless-click! hl (+ (rect-x b) 5) (+ (rect-y b) 5)) (headless-frame! hl)
      (check-equal? (date-hour (signal-peek now)) 0 "midnight")
      (check-equal? (text-field-text hour) "12")
      (check-equal? (date-minute (signal-peek now)) 30))))
