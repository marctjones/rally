#lang racket/base
;; What the table of expenses.rkt holds, in plain Racket: expenses, their texts, and how they are sorted and found
(require racket/date racket/list racket/match racket/string)
(provide sample-expenses (struct-out expense) categories headings widths today cell-text with-text expense-less? keeps?
         parse-day parse-cents cents->text)

;; date: "yyyy-mm-dd", which sorts as text; cents: an exact integer
(struct expense (id date what category cents) #:transparent)

(define categories '("Food" "Travel" "Office" "Home" "Other"))
(define headings '("Date" "What for" "Category" "Amount"))
(define widths '(110 270 130 110))

;; ---- texts and values ----
(define (cents->text c)
  (define a (abs c))
  (define r (number->string (remainder a 100)))
  (format "~a~a.~a~a" (if (negative? c) "-" "") (quotient a 100)
          (if (< (string-length r) 2) "0" "") r))

(define (parse-cents s)
  (match (string-trim s)
    [(regexp #px"^([0-9]{1,9})(?:[.]([0-9]{1,2}))?$" (list _ whole part))
     (+ (* 100 (string->number whole))
        (match part
          [#f 0]
          [(? (lambda (p) (= 1 (string-length p)))) (* 10 (string->number part))]
          [_ (string->number part)]))]
    [_ #f]))

(define (parse-day s)
  (match (string-trim s)
    [(and t (pregexp #px"^([0-9]{4})-([0-9]{2})-([0-9]{2})$" (list _ y m d)))
     (define-values (year month day) (apply values (map string->number (list y m d))))
     (define leap? (and (zero? (modulo year 4)) (or (positive? (modulo year 100)) (zero? (modulo year 400)))))
     (and (<= 1 month 12)
          (<= 1 day (list-ref (list 31 (if leap? 29 28) 31 30 31 30 31 31 30 31 30 31) (sub1 month)))
          t)]
    [_ #f]))

(define (today)
  (parameterize ([date-display-format 'iso-8601]) (date->string (current-date))))

(define (cell-text e column)
  (case column
    [(0) (expense-date e)]
    [(1) (expense-what e)]
    [(2) (expense-category e)]
    [else (cents->text (expense-cents e))]))

;; The expense with text put in a column, or a string that says what is wrong.
(define (with-text e column text)
  (define t (string-trim text))
  (case column
    [(0) (define d (parse-day t))
         (if d (struct-copy expense e [date d]) (format "\"~a\" is not a date. Write it as 2026-03-31." t))]
    [(1) (struct-copy expense e [what t])]
    [(2) (define c (findf (lambda (c) (string-ci=? c t)) categories))
         (if c (struct-copy expense e [category c]) (format "\"~a\" is not a category." t))]
    [else (define n (parse-cents t))
          (if n (struct-copy expense e [cents n]) (format "\"~a\" is not an amount. Write it as 12.50." t))]))

(define (expense-less? order)
  (match order
    [#f (lambda (a b) #f)]
    [(cons column direction)
     (define less?
       (case column
         [(0) (lambda (a b) (string<? (expense-date a) (expense-date b)))]
         [(1) (lambda (a b) (string-ci<? (expense-what a) (expense-what b)))]
         [(2) (lambda (a b) (string<? (expense-category a) (expense-category b)))]
         [else (lambda (a b) (< (expense-cents a) (expense-cents b)))]))
     (if (eq? direction 'ascending) less? (lambda (a b) (less? b a)))]))

(define (keeps? sought)
  (define s (string-downcase (string-trim sought)))
  (if (string=? s "")
      (lambda (e) #t)
      (lambda (e) (for/or ([c (in-range 4)]) (string-contains? (string-downcase (cell-text e c)) s)))))

(define (sample-expenses n)
  (define things '#("Lunch" "Train ticket" "Paper" "Lamp" "Coffee" "Taxi" "Stamps"))
  (define kinds '#("Food" "Travel" "Office" "Home" "Food" "Travel" "Office"))
  (for/list ([i (in-range n)])
    (define k (modulo (* i 5) 7))
    (expense (gensym) (format "2026-~a-~a" (two (add1 (modulo (* i 7) 12))) (two (add1 (modulo (* i 11) 28))))
             (format "~a ~a" (vector-ref things k) (add1 i)) (vector-ref kinds k)
             (+ 100 (modulo (* i 7919) 20000)))))
(define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
