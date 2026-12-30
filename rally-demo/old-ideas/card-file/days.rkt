#lang racket/base
;; Days as texts, 2027-01-05, and the days that a line speaks of: today, tomorrow, Tuesday, in 3 days, 5 January, 2027-01-05.
(require racket/contract/base racket/list racket/match racket/string)
(provide (contract-out [day/c flat-contract?] [today (-> day/c)] [day-after (-> day/c exact-integer? day/c)] [day-text (-> day/c string?)] [day-short (-> day/c string?)]
                       [days-in (-> string? day/c (listof (list/c (cons/c exact-nonnegative-integer? exact-nonnegative-integer?) day/c string?)))]))

(define month-names '("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"))
(define weekdays '("Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday"))

;; A day's number, counted from 1 March of the year 0, and back (the days of the civil calendar)
(define (number-of y m d)
  (define y* (if (<= m 2) (sub1 y) y))
  (define era (quotient y* 400))
  (define of-era (- y* (* era 400)))
  (define of-year (+ (quotient (+ (* 153 (modulo (+ m 9) 12)) 2) 5) (sub1 d)))
  (+ (* era 146097) (* of-era 365) (quotient of-era 4) (- (quotient of-era 100)) of-year))
(define (day-of n)
  (define era (quotient n 146097))
  (define doe (- n (* era 146097)))
  (define yoe (quotient (- doe (quotient doe 1460) (- (quotient doe 36524)) (quotient doe 146096)) 365))
  (define doy (- doe (- (+ (* 365 yoe) (quotient yoe 4)) (quotient yoe 100))))
  (define mp (quotient (+ (* 5 doy) 2) 153))
  (define m (add1 (modulo (+ mp 2) 12)))
  (written (+ yoe (* era 400) (if (<= m 2) 1 0)) m (add1 (- doy (quotient (+ (* 153 mp) 2) 5)))))
(define (two n) (if (< n 10) (format "0~a" n) (format "~a" n)))
(define (written y m d) (format "~a-~a-~a" y (two m) (two d)))
(define (parts s) (match (and (string? s) (regexp-match #px"^([1-9]\\d{3})-(\\d\\d)-(\\d\\d)$" s)) [(list _ y m d) (map string->number (list y m d))] [_ #f]))
(define (there? y m d) (and (<= 1 m 12) (<= 1 d 31) (equal? (day-of (number-of y m d)) (written y m d))))
(define day/c (flat-named-contract 'day (lambda (s) (define p (parts s)) (and p (apply there? p)))))

(define (day-number s) (apply number-of (parts s)))
(define (today) (define d (seconds->date (current-seconds))) (written (date-year d) (date-month d) (date-day d)))
(define (day-after s n) (day-of (+ n (day-number s))))
(define (weekday s) (modulo (+ 3 (day-number s)) 7))                         ; 0 is Sunday: 1 March 0000 was a Wednesday
(define (day-text s) (match-define (list y m d) (parts s)) (format "~a, ~a ~a ~a" (list-ref weekdays (weekday s)) d (list-ref month-names (sub1 m)) y))

(define (day-short s) (match-define (list y m d) (parts s)) (format "~a ~a ~a ~a" (substring (list-ref weekdays (weekday s)) 0 3) d (substring (list-ref month-names (sub1 m)) 0 3) y))
(define months (string-join month-names "|"))
(define dates (pregexp (format "(?i:\\b(\\d{4}-\\d\\d-\\d\\d)\\b|\\b(\\d{1,2}) (~a)\\b(?: (\\d{4}))?|\\b(~a) (\\d{1,2})\\b(?:,? (\\d{4}))?|\\b(~a)\\b|\\b(today|tomorrow)\\b|\\bin (\\d{1,3}) days\\b)" months months (string-join weekdays "|"))))
(define (index-in name names) (index-where names (lambda (n) (string-ci=? n name))))

;; Where a day is written, the day, and why it is that one.
(define (days-in text today)
  (match-define (list this-year _ _) (parts today))
  (define (dated y m d words)
    (define year (cond [y (string->number y)] [else #f]))
    (define (try y) (and (there? y m d) (written y m d)))
    (cond [year (define day (try year)) (and day (list day (format "The line says “~a”." words)))]
          [else (define day (for/first ([y (in-list (list this-year (add1 this-year)))] #:when (and (try y) (string>=? (try y) today))) (try y)))
                (and day (list day (format "“~a” without a year is the next one that comes: ~a." words (day-text day))))]))
  (for*/list ([at (in-list (regexp-match-positions* dates text))]
              [words (in-value (substring text (car at) (cdr at)))]
              [found (in-value
                      (match (regexp-match dates words)
                        [(list _ iso d m y m2 d2 y2 weekday-name near in)
                         (cond
                           [iso (and (day/c iso) (list iso (format "The line says “~a”." iso)))]
                           [d (dated y (add1 (index-in m month-names)) (string->number d) words)]
                           [m2 (dated y2 (add1 (index-in m2 month-names)) (string->number d2) words)]
                           [weekday-name
                            (define ahead (add1 (modulo (- (index-in weekday-name weekdays) (weekday today) 1) 7)))
                            (define day (day-after today ahead))
                            (list day (format "“~a” is the next one after ~a: ~a." words (day-text today) (day-text day)))]
                           [near (define day (if (string-ci=? near "today") today (day-after today 1))) (list day (format "It was written on ~a." (day-text today)))]
                           [else (define day (day-after today (string->number in))) (list day (format "“~a”, counted from ~a." words (day-text today)))])]))]
              #:when found)
    (cons at found)))
