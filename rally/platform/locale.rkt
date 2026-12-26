#lang racket/base
;; Numbers, dates and plurals (rally #348), the way the person writes them: their system's formats,
;; with the changes they made to them in its settings.
;;
;; Two parts. The formatting is ICU's (private/icu.rkt), which all three systems ship, so one rule
;; holds everywhere. What differs by system is what the person chose: their locale, the separators
;; and date patterns they changed, the first day of their week. A backend per OS
;; (private/locale-*.rkt) reads that, and a test backend answers as told.
;;
;; `current-format-locale` is #f for the person's own choices, or a BCP 47 tag ("de-DE") for that locale's
;; standard formats, whatever this computer is set to. (racket/base has a `current-locale` of its own,
;; for comparing strings; it is not this.)
(require racket/contract/base racket/lazy-require racket/math racket/string
         "private/os.rkt")

(provide
 (struct-out locale-preferences)
 (contract-out
  [locale-tag? (-> any/c boolean?)]
  [current-format-locale (parameter/c (or/c #f locale-tag?))]
  [format-number (->* (rational?)
                      (#:decimals (or/c #f (integer-in 0 100)) #:grouping? any/c)
                      string?)]
  [parse-number (-> string? (or/c #f (and/c rational? exact?)))]
  [format-date (->* (date?) (date-style?) string?)]
  [format-time (->* (date?) (date-style?) string?)]
  [date-style? (-> any/c boolean?)]
  [plural-category (-> rational? plural-category?)]
  [plural-category? (-> any/c boolean?)]
  [plural (->* (rational? string? string?)
               (#:zero (or/c #f string?) #:two (or/c #f string?)
                #:few (or/c #f string?) #:many (or/c #f string?))
               string?)]
  [first-day-of-week (-> (integer-in 0 6))]
  [locale-backend? (-> any/c boolean?)]
  [make-locale-backend (-> #:name symbol? #:preferences (-> locale-preferences?) locale-backend?)]
  [locale-backend-name (-> locale-backend? symbol?)]
  [current-locale-backend (parameter/c (or/c #f locale-backend?))]
  [system-locale-backend (-> locale-backend?)]
  [make-test-locale-backend
   (->* ()
        (#:formats string?
         #:language (or/c #f string?)
         #:decimal (or/c #f string?)
         #:group (or/c #f string?)
         #:date-patterns (hash/c date-style? string?)
         #:first-day (or/c #f (integer-in 0 6)))
        locale-backend?)]))

(lazy-require ["private/locale-macos.rkt" (macos-locale-backend)]
              ["private/locale-windows.rkt" (windows-locale-backend)]
              ["private/locale-unix.rkt" (unix-locale-backend)]
              ["private/icu.rkt" (icu-format-number icu-number-symbols icu-format-date icu-format-time
                                  icu-plural-category icu-first-day-of-week)])

;; ---- what the person chose ------------------------------------------------------------------

;; numbers, dates: the locales numbers and dates are written in, which a system lets a person set
;; apart from language, the one their programs speak. Each is a BCP 47 tag or an ICU locale id.
;; decimal, group: separators the person chose in place of the locale's, or #f.
;; date-patterns: ICU date patterns they chose, by style; a style not there is the locale's own.
;; first-day: 0 (Sunday) to 6, or #f for the locale's.
(struct locale-preferences (numbers dates language decimal group date-patterns first-day)
  #:transparent
  #:guard (lambda (numbers dates language decimal group patterns first-day name)
            (for ([s (list numbers dates language)])
              (unless (string? s) (raise-argument-error name "string?" s)))
            (for ([s (list decimal group)])
              (unless (or (not s) (string? s)) (raise-argument-error name "(or/c #f string?)" s)))
            (unless (hash? patterns) (raise-argument-error name "hash?" patterns))
            (unless (or (not first-day) (and (exact-integer? first-day) (<= 0 first-day 6)))
              (raise-argument-error name "(or/c #f (integer-in 0 6))" first-day))
            (values numbers dates language decimal group patterns first-day)))

(struct locale-backend (name preferences))
(define (make-locale-backend #:name name #:preferences preferences)
  (locale-backend name preferences))

(define system-backend #f)
(define (system-locale-backend)
  (unless system-backend
    (set! system-backend
          (case (platform-os)
            [(macos) (macos-locale-backend)]
            [(windows) (windows-locale-backend)]
            [else (unix-locale-backend)])))
  system-backend)

;; #f means the system's backend, loaded on first use
(define current-locale-backend (make-parameter #f))

(define (make-test-locale-backend #:formats [formats "en-US"] #:language [language #f]
                                  #:decimal [decimal #f] #:group [group #f]
                                  #:date-patterns [patterns (hash)] #:first-day [first-day #f])
  (define chosen
    (locale-preferences formats formats (or language formats) decimal group patterns first-day))
  (make-locale-backend #:name 'test #:preferences (lambda () chosen)))

(define (locale-tag? v)
  (and (string? v) (regexp-match? #px"^[A-Za-z]{2,3}(-[A-Za-z0-9]{1,8})*$" v)))

(define current-format-locale (make-parameter #f))

;; Asked for at each call, so a change in the system's settings shows without a restart.
(define (preferences)
  (define tag (current-format-locale))
  (if tag
      (locale-preferences tag tag tag #f #f (hash) #f)
      ((locale-backend-preferences (or (current-locale-backend) (system-locale-backend))))))

;; ---- numbers --------------------------------------------------------------------------------

;; n as ICU reads a number: a decimal string, so a whole number of any size stays exact.
(define (decimal-string n)
  (cond
    [(exact-integer? n) (number->string n)]
    [else
     (define x (exact->inexact n))
     (cond [(infinite? x) (number->string (exact-round n))]
           [(zero? x) "0"]                  ; not "-0"
           [else (number->string x)])]))

;; Without #:decimals, the locale's own rule: at most three decimals, and none it does not need.
(define (format-number n #:decimals [decimals #f] #:grouping? [grouping? #t])
  (define p (preferences))
  (icu-format-number (locale-preferences-numbers p) (decimal-string n)
                     #:decimals decimals #:grouping? grouping?
                     #:decimal (locale-preferences-decimal p) #:group (locale-preferences-group p)))

;; The number a person typed, exact, or #f. Read here and not by ICU, whose parser takes a group
;; separator anywhere: "2.5" typed by a German would be twenty-five.
(define (parse-number text)
  (define p (preferences))
  (define-values (decimal group minus zero primary secondary)
    (icu-number-symbols (locale-preferences-numbers p)
                        #:decimal (locale-preferences-decimal p)
                        #:group (locale-preferences-group p)))
  (read-number text #:decimal decimal #:group group #:minus minus #:zero zero
               #:primary primary #:secondary secondary))

;; Marks a right-to-left locale puts around its signs; nobody types them.
(define (strip-marks s) (regexp-replace* #rx"[\u061C\u200E\u200F]" s ""))

(define (read-number text #:decimal decimal #:group group #:minus minus #:zero zero
                     #:primary primary #:secondary secondary)
  ;; the locale's own digits become ASCII ones
  (define z (char->integer (string-ref zero 0)))
  (define ascii
    (list->string
     (for/list ([c (in-string (strip-marks (string-trim text)))])
       (define d (- (char->integer c) z))
       (if (<= 0 d 9) (string-ref "0123456789" d) c))))
  (define-values (sign unsigned)
    (let loop ([signs (list (cons "-" -1) (cons "\u2212" -1) (cons (strip-marks minus) -1)
                            (cons "+" 1))])
      (cond [(null? signs) (values 1 ascii)]
            [(string-prefix? ascii (caar signs))
             (values (cdar signs) (substring ascii (string-length (caar signs))))]
            [else (loop (cdr signs))])))
  (define parts (string-split unsigned (strip-marks decimal) #:trim? #f))
  (define whole (if (pair? parts) (car parts) ""))
  (define fraction (if (and (pair? parts) (pair? (cdr parts))) (cadr parts) ""))
  (define digits (and (<= (length parts) 2) (ungroup whole group primary secondary)))
  (and digits
       (regexp-match? #px"^[0-9]*$" fraction)
       (positive? (+ (string-length digits) (string-length fraction)))
       (* sign (+ (if (string=? digits "") 0 (string->number digits 10))
                  (if (string=? fraction "")
                      0
                      (/ (string->number fraction 10) (expt 10 (string-length fraction))))))))

;; The digits of a whole part written with or without group separators, or #f when a separator is
;; not where the locale puts one.
(define (ungroup whole group primary secondary)
  ;; a space of any width stands for a space, and the typed apostrophe for the printed one
  (define (same s)
    (regexp-replace* #rx"\u2019" (regexp-replace* #rx"[\u00A0\u2009\u202F]" s " ") "'"))
  (cond
    [(regexp-match? #px"^[0-9]*$" whole) whole]
    [else
     (define groups (string-split (same whole) (same group) #:trim? #f))
     (define (digits? s low high)
       (and (regexp-match? #px"^[0-9]+$" s) (<= low (string-length s) high)))
     (and (pair? groups)
          (pair? (cdr groups))
          (digits? (car groups) 1 (if (null? (cddr groups)) (max primary secondary) secondary))
          (let loop ([rest (cdr groups)])
            (if (null? (cdr rest))
                (digits? (car rest) primary primary)
                (and (digits? (car rest) secondary secondary) (loop (cdr rest)))))
          (string-append* groups))]))

;; ---- dates ----------------------------------------------------------------------------------

(define (date-style? v) (and (memq v '(short medium long full)) #t))

;; Days from 1 January 1970 to a day of the Gregorian calendar (Howard Hinnant's days_from_civil).
(define (days-from-epoch year month day)
  (define y (if (<= month 2) (sub1 year) year))
  (define era (floor (/ y 400)))
  (define year-of-era (- y (* era 400)))
  (define day-of-year (+ (quotient (+ (* 153 (+ month (if (> month 2) -3 9))) 2) 5) (sub1 day)))
  (define day-of-era (+ (* year-of-era 365) (quotient year-of-era 4) (- (quotient year-of-era 100))
                        day-of-year))
  (+ (* era 146097) day-of-era -719468))

;; The day the date's fields name, whatever its time zone: a birthday is the same day everywhere.
;; Noon UTC, formatted in UTC.
(define (format-date d [style 'medium])
  (define p (preferences))
  (define milliseconds
    (* 1000 (+ (* 86400 (days-from-epoch (date-year d) (date-month d) (date-day d))) 43200)))
  (icu-format-date (locale-preferences-dates p) (exact->inexact milliseconds) style
                   (hash-ref (locale-preferences-date-patterns p) style #f)))

;; The hour, minute and second of d, whatever its time zone, as format-date takes the day: noon UTC for the date is
;; not used; the clock is that of the date, formatted in UTC.
(define (format-time d [style 'short])
  (define p (preferences))
  (define milliseconds
    (* 1000 (+ (* 86400 (days-from-epoch (date-year d) (date-month d) (date-day d)))
               (* 3600 (date-hour d)) (* 60 (date-minute d)) (date-second d))))
  (icu-format-time (locale-preferences-dates p) (exact->inexact milliseconds) style #f))

(define (first-day-of-week)
  (define p (preferences))
  (or (locale-preferences-first-day p)
      (icu-first-day-of-week (locale-preferences-dates p))))

;; ---- plurals --------------------------------------------------------------------------------

(define (plural-category? v) (and (memq v '(zero one two few many other)) #t))

;; By the rules of the language, not of the number formats: a plural is part of a sentence.
(define (plural-category n)
  ;; the rules look at the last six digits at most, so a number too big for a flonum keeps those
  (define x (if (> (abs n) #e1e15)
                (+ 1000000 (remainder (exact-truncate n) 1000000))
                n))
  (icu-plural-category (locale-preferences-language (preferences)) (exact->inexact x)))

;; The form of a word that goes with n. A form not given is `other`.
(define (plural n one other #:zero [zero #f] #:two [two #f] #:few [few #f] #:many [many #f])
  (or (case (plural-category n)
        [(zero) zero]
        [(one) one]
        [(two) two]
        [(few) few]
        [(many) many]
        [else #f])
      other))

(module+ test
  (require rackunit)
  (define (read s #:decimal [decimal "."] #:group [group ","] #:primary [primary 3]
                #:secondary [secondary 3])
    (read-number s #:decimal decimal #:group group #:minus "-" #:zero "0"
                 #:primary primary #:secondary secondary))
  (check-equal? (read "1,234,567.25") 4938269/4)
  (check-equal? (read "12,34,567" #:secondary 2) 1234567)
  (check-equal? (list (read ".5") (read "5.") (read " -0.10 ")) '(1/2 5 -1/10))
  (for ([bad '("" "-" "." "1,23" "12,3456" ",123" "1,,234" "1.2.3" "1e5" "12abc" "1.5,000")])
    (check-false (read bad) (format "~s" bad)))
  (check-equal? (days-from-epoch 1970 1 1) 0)
  (check-equal? (days-from-epoch 2000 3 1) 11017)
  (check-equal? (days-from-epoch 1969 12 31) -1))
