#lang racket/base
;; rally/platform/locale (rally #348). The formats asked for by a tag are ICU's, the same on every
;; system; the person's own are whatever this computer is set to, so only their shape is checked.
(require rackunit racket/string rally/platform/locale)

(define-syntax-rule (in-locale tag body ...)
  (parameterize ([current-format-locale tag]) body ...))

(define (day year month day)
  (date 0 0 0 day month year 0 0 #f 0))

(test-case "numbers as the locale writes them"
  (check-equal? (in-locale "en-US" (format-number 1234567.5)) "1,234,567.5")
  (check-equal? (in-locale "de-DE" (format-number 1234567.5)) "1.234.567,5")
  (check-equal? (in-locale "de-DE" (format-number 2.5)) "2,5")
  (check-equal? (in-locale "en-IN" (format-number 1234567)) "12,34,567")
  (check-equal? (in-locale "en-US" (format-number (expt 10 20))) "100,000,000,000,000,000,000")
  (check-equal? (in-locale "en-US" (format-number 1/3)) "0.333")
  (check-equal? (in-locale "en-US" (format-number -0.0)) "0")
  (check-equal? (in-locale "en-US" (format-number 2 #:decimals 2)) "2.00")
  (check-equal? (in-locale "en-US" (format-number 2.675 #:decimals 2)) "2.68")
  (check-equal? (in-locale "en-US" (format-number 2.5 #:decimals 0)) "2")
  (check-equal? (in-locale "en-US" (format-number 0.00001 #:decimals 5)) "0.00001")
  (check-equal? (in-locale "en-US" (format-number 12345 #:grouping? #f)) "12345")
  ;; longer than the first buffer asked for
  (check-equal? (string-length (in-locale "en-US" (format-number (expt 10 150)))) 201))

(test-case "a typed number is read by the same separators"
  (check-equal? (in-locale "de-DE" (parse-number "2,5")) 5/2)
  (check-equal? (in-locale "de-DE" (parse-number "1.234,5")) 2469/2)
  (check-false (in-locale "de-DE" (parse-number "2.5")) "a group separator out of place")
  (check-equal? (in-locale "en-US" (parse-number "-1,234")) -1234)
  (check-equal? (in-locale "en-IN" (parse-number "12,34,567")) 1234567)
  (check-equal? (in-locale "de-CH" (parse-number "1'234")) 1234 "the typed apostrophe")
  (check-equal? (in-locale "fr-FR" (parse-number "1 234,5")) 2469/2 "a plain space")
  (check-false (in-locale "en-US" (parse-number "twelve")))
  ;; what is written is read back, in locales with their own marks, signs and digits
  (for ([tag '("en-US" "de-DE" "de-CH" "fr-FR" "sv-SE" "en-IN" "ar-EG" "fa-IR")])
    (for ([n (quote (0 7 -1234567 5/4 -2001/2))])
      (check-equal? (in-locale tag (parse-number (format-number n))) n (format "~a ~a" tag n)))))

(test-case "dates"
  (define d (day 2026 12 22))
  (check-equal? (in-locale "de-DE" (format-date d 'long)) "22. Dezember 2026")
  (check-equal? (in-locale "de-DE" (format-date d 'short)) "22.12.26")
  (check-equal? (in-locale "en-US" (format-date d)) "Dec 22, 2026")
  (check-equal? (in-locale "en-US" (format-date d 'full)) "Tuesday, December 22, 2026")
  (check-equal? (in-locale "en-US" (format-date (day 1969 7 20) 'long)) "July 20, 1969"))

(test-case "the first day of the week"
  (check-equal? (in-locale "en-US" (first-day-of-week)) 0)
  (check-equal? (in-locale "de-DE" (first-day-of-week)) 1))

(test-case "plurals by the language's rule"
  (define (english n) (in-locale "en" (plural n "file" "files")))
  (check-equal? (map english '(0 1 2 1.5)) '("files" "file" "files" "files"))
  (check-equal? (in-locale "fr" (plural 0 "fichier" "fichiers")) "fichier")
  (define (polish n) (in-locale "pl" (plural n "plik" "plików" #:few "pliki")))
  (check-equal? (map polish '(1 2 5 22)) '("plik" "pliki" "plików" "pliki"))
  (check-equal? (in-locale "ar" (map plural-category '(0 1 2 3 11 100)))
                '(zero one two few many other))
  (check-equal? (in-locale "en" (plural-category (expt 10 400))) 'other))

(test-case "the person's choices come before the locale's own"
  (define chosen
    (make-test-locale-backend #:formats "en-US" #:language "pl" #:decimal "," #:group " "
                              #:date-patterns (hash 'short "yyyy-MM-dd") #:first-day 3))
  (parameterize ([current-locale-backend chosen])
    (check-equal? (format-number 1234.5) "1 234,5")
    (check-equal? (parse-number "1 234,5") 2469/2)
    (check-equal? (format-date (day 2026 1 5) 'short) "2026-01-05")
    (check-equal? (format-date (day 2026 1 5) 'long) "January 5, 2026")
    (check-equal? (first-day-of-week) 3)
    (check-equal? (plural-category 2) 'few "the language, not the formats' locale")
    ;; a named locale is that locale's standard formats
    (in-locale "en-US" (check-equal? (format-number 1234.5) "1,234.5"))))

(test-case "this computer's own settings"
  (check-true (string-contains? (format-number 1234567) "234"))
  (check-equal? (parse-number (format-number 1234.5)) 2469/2)
  (for ([style '(short medium long full)])
    (check-regexp-match #rx"[0-9]" (format-date (day 2026 12 22) style)))
  (check-true (<= 0 (first-day-of-week) 6))
  (check-not-false (plural-category 1)))

(test-case "contracts"
  (check-exn exn:fail:contract? (lambda () (current-format-locale "de_DE")))
  (check-exn exn:fail:contract? (lambda () (format-number +inf.0)))
  (check-exn exn:fail:contract? (lambda () (format-date (day 2026 1 1) 'tiny))))
