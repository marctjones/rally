#lang racket/base
;; Finding and replacing (search.rkt, rally #285): what counts as a match, and that reading a text in stretches finds
;; what reading it whole does.
(require rackunit racket/list racket/string "../main.rkt" "gen.rkt")

(define (all s str) (search-matches s (string->text str)))
(define (found s str) (map (lambda (m) (substring str (car m) (cdr m))) (all s str)))

(test-case "plain text: letters whatever their case, unless it counts; nothing that overlaps"
  (check-equal? (all (text-search "ab") "ab x AB aB") '((0 . 2) (5 . 7) (8 . 10)))
  (check-equal? (all (text-search "ab" #:case? #t) "ab x AB") '((0 . 2)))
  (check-equal? (found (text-search "été") "ÉTÉ été ete") '("ÉTÉ" "été"))
  (check-equal? (all (text-search "aa") "aaaaa") '((0 . 2) (2 . 4)))
  (check-equal? (all (text-search "a.b*") "a.b* aXbb") '((0 . 4)) "a plain query is no pattern")
  (check-equal? (all (text-search "b\nc") "a b\nc d") '((2 . 5)))
  (check-equal? (all (text-search "") "abc") '()))

(test-case "whole words, of any script"
  (check-equal? (all (text-search "cat" #:whole-word? #t) "cat concat cat's cat_1 (cat)") '((0 . 3) (11 . 14) (24 . 27)))
  (check-equal? (all (text-search "t" #:whole-word? #t) "été t") '((4 . 5)))
  (check-equal? (all (text-search "-x" #:whole-word? #t) "a-x -xy") '((1 . 3)) "an end that is no letter is in no word")
  (check-equal? (all (text-search "a+" #:regexp? #t #:whole-word? #t) "aa ab a") '((0 . 2) (6 . 7))))

(test-case "patterns: a line at a time, no empty match, and an error is no exception"
  (check-equal? (found (text-search "^a.*$" #:regexp? #t) "abc\r\nxa\nA1") '("abc" "A1"))
  (check-equal? (found (text-search "\\s+" #:regexp? #t) "a \n b") '(" " " "))
  (check-equal? (found (text-search "x*" #:regexp? #t) "axxb") '("xx"))
  (check-equal? (search-next (text-search "^a" #:regexp? #t) (string->text "ba a") 1) #f "the middle of a line is not its start")
  (define bad (text-search "a)|(b" #:regexp? #t))
  (check-true (string? (search-error bad)))
  (check-equal? (list (search-next bad (string->text "ab") 0) (all bad "ab")) '(#f ()))
  (check-false (search-error (text-search "(" ))))

(test-case "next and previous go round the ends"
  (define s (text-search "ab")) (define t (string->text "ab x ab y AB"))
  (define (steps go) (for/list ([pos '(0 1 7 11 12)]) (go s t pos)))
  (check-equal? (steps search-next) '((0 . 2) (5 . 7) (10 . 12) (0 . 2) (0 . 2)))
  (check-equal? (steps search-previous) '((10 . 12) (10 . 12) (5 . 7) (5 . 7) (10 . 12)))
  (check-false (search-next (text-search "q") t 3))
  (check-false (search-previous (text-search "q") t 3)))

(test-case "counting up to a match says which it is; a range is a match or not"
  (define s (text-search "ab")) (define t (string->text "ab x ab y AB"))
  (check-equal? (list (search-count s t) (search-count s t #:to 7) (search-count s t #:from 1 #:to 6)) '(3 2 0))
  (check-equal? (list (search-match? s t 5 7) (search-match? s t 5 6) (search-match? s t 4 7) (search-match? s t 3 3) (search-match? s t 11 20))
                '(#t #f #f #f #f)))

(test-case "replacing: one transaction; a pattern's groups are put in"
  (define (replaced s str with)
    (define e (make-editor-state str))
    (editor-state-string (apply-transaction e (make-transaction e #:changes (search-replacements s (editor-state-text e) with)))))
  (check-equal? (replaced (text-search "a") "banana" "\\1") "b\\1n\\1n\\1")
  (check-equal? (replaced (text-search "(\\w+), (\\w+)(x)?" #:regexp? #t) "Doe, Jo\nRoe, Al" "\\2 \\1\\3[\\0]\\\\\\n") "Jo Doe[Doe, Jo]\\\n\nAl Roe[Roe, Al]\\\n")
  (check-equal? (search-replacements (text-search "a") (string->text "aXa") "b" #:from 1) '((2 3 "b"))))

(test-case "two searches made alike are equal, so a view given one again has nothing new"
  (check-equal? (text-search "a" #:regexp? #t) (text-search "a" #:regexp? #t))
  (check-not-equal? (text-search "a") (text-search "a" #:case? #t)))

(test-case "a match over the seam of two stretches is found from both sides"
  (define t (string->text (string-append "b\n" (make-string 995 #\c) "\n" (make-string 30000 #\d))))
  (for ([query '("b\nc" "c\nd")])
    (check-equal? (search-previous (text-search query) t (text-length t)) (search-next (text-search query) t 0)))
  (define long (string->text (make-string 50000 #\e)))
  (define s (text-search (make-string 45000 #\e)))
  (check-equal? (search-previous s long 50000) '(0 . 45000) "told apart from the start of the line, as search-matches does"))

;; Texts longer than the longest stretch, with matches over every seam, and lines longer than a stretch.
(define pieces
  (vector "ab" "a" "b" "\n" "ab ab\n" (make-string 700 #\x) (make-string 5000 #\y) (string-append (make-string 63999 #\z) "ab")))
(define (random-long-string rng)
  (string-append* (for/list ([_ (in-range (random 31 rng))]) (vector-ref pieces (random (vector-length pieces) rng)))))
(test-case "a long text read in stretches gives what the whole string does"
  (run-property "search" #:runs 60
    (lambda (rng run)
      (define str (random-long-string rng))
      (define s (text-search "ab" #:regexp? (odd? run)))
      (define t (string->text str))
      (define matches (regexp-match-positions* #rx"ab" str))
      (define pos (random-pos rng (string-length str)))
      (check-equal? (search-matches s t) matches)
      (check-equal? (search-count s t) (length matches))
      (check-equal? (search-next s t pos) (or (findf (lambda (m) (>= (car m) pos)) matches) (and (pair? matches) (first matches))))
      (check-equal? (search-previous s t pos) (or (findf (lambda (m) (<= (cdr m) pos)) (reverse matches)) (and (pair? matches) (last matches)))))))
