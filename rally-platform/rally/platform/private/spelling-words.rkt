#lang racket/base
;; Words for the spelling backends that check one word at a time (Enchant, the test backend): runs of
;; letters and combining marks, with an apostrophe (' or ’) inside a word kept as part of it, so
;; "don't" is one word and "'quoted'" is "quoted". A run with a digit in it is not a word to check.
;; Positions are string positions.
(require racket/contract/base)
(provide (contract-out
          [word-spans (-> string? (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)))]
          [plain-apostrophes (-> string? string?)]
          [language->underscore (-> string? string?)]
          [language->hyphen (-> string? string?)]))

(define (letter? c)
  (and (memq (char-general-category c) '(lu ll lt lm lo mn mc me)) #t))
(define (apostrophe? c) (memv c '(#\' #\u2019)))
(define (word-char? c) (or (letter? c) (char-numeric? c)))

(define (word-spans text)
  (define n (string-length text))
  (let loop ([i 0] [acc '()])
    (cond
      [(>= i n) (reverse acc)]
      [(not (word-char? (string-ref text i))) (loop (add1 i) acc)]
      [else
       (define end
         (let scan ([j i])
           (cond
             [(and (< j n) (word-char? (string-ref text j))) (scan (add1 j))]
             ;; an apostrophe between two word characters belongs to the word
             [(and (< (add1 j) n) (apostrophe? (string-ref text j)) (word-char? (string-ref text (add1 j))))
              (scan (add1 j))]
             [else j])))
       (define digits? (for/or ([c (in-string text i end)]) (char-numeric? c)))
       (loop end (if digits? acc (cons (cons i end) acc)))])))

(define (plain-apostrophes w) (regexp-replace* #rx"\u2019" w "'"))

;; "en-US" and "en_US" are the same language: BCP 47 spells it with a hyphen (Windows), Enchant and
;; macOS with an underscore.
(define (language->underscore tag) (regexp-replace* #rx"-" tag "_"))
(define (language->hyphen tag) (regexp-replace* #rx"_" tag "-"))

(module+ test
  (require rackunit)
  (define (words s) (for/list ([sp (word-spans s)]) (substring s (car sp) (cdr sp))))
  (check-equal? (words "I saw teh cat.") '("I" "saw" "teh" "cat"))
  (check-equal? (words "don't 'quoted' it’s") '("don't" "quoted" "it’s"))
  (check-equal? (words "Grüße, teh x2 a-b") '("Grüße" "teh" "a" "b"))
  (check-equal? (word-spans "Grüße, teh") '((0 . 5) (7 . 10)))
  (check-equal? (language->hyphen "en_US") "en-US"))
