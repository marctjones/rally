#lang racket/base
;; A text as macOS's accessibility clients count it (host/cocoa/ax-text.rkt, rally #180): UTF-16 units, line numbers and
;; characters as a person counts them. Pure, so it runs on every OS.
(require rackunit racket/list racket/string "../rally/private/host/cocoa/ax-text.rkt" "../rally/private/tree/semantics.rkt")
(define (run a s) (text-run a s #f))
(define (lines t) (let loop ([k 0]) (define-values (a b) (line-range t k)) (if a (cons (cons a b) (loop (add1 k))) '())))

(test-case "an emoji is two units; a position inside it is its start"
  (define t (make-ax-text "a\U0001F600b" '()))
  (check-equal? (map (lambda (i) (char->unit t i)) '(0 1 2 3 9)) '(0 1 3 4 4))
  (check-equal? (map (lambda (u) (unit->char t u)) '(0 1 2 3 4 9)) '(0 1 1 2 3 3)))

(test-case "lines are the rows where they are known, and the text's own elsewhere"
  (define s "one\ntwo words here\nthree\nfour\n")
  (check-equal? (lines (make-ax-text s '())) '((0 . 4) (4 . 19) (19 . 25) (25 . 30) (30 . 30)))
  (define wrapped (make-ax-text s (list (run 4 "two words ") (run 14 "here\n") (run 19 "three\n"))))
  (check-equal? (lines wrapped) '((0 . 4) (4 . 14) (14 . 19) (19 . 25) (25 . 30) (30 . 30)))
  (check-equal? (map (lambda (i) (line-at wrapped i)) '(0 4 13 14 29 30 99)) '(0 1 1 2 4 5 5))
  (check-equal? (lines (make-ax-text s (list (run 4 "two words here\nthree\n")))) '((0 . 4) (4 . 25) (25 . 30) (30 . 30)) "a fold is one row")
  (check-equal? (lines (make-ax-text "" (list (run 0 "")))) '((0 . 0))))

(test-case "a character is what a person counts as one; a NUL does not end the text"
  (define t (make-ax-text "ae\u0301\U0001F468\u200D\U0001F469z" '()))
  (define (cluster i) (call-with-values (lambda () (cluster-range t i)) cons))
  (check-equal? (map cluster '(0 1 2 3 5 6 7)) '((0 . 1) (1 . 3) (1 . 3) (3 . 6) (3 . 6) (6 . 7) (7 . 7)))
  (check-equal? (ax-text-string (make-ax-text "a\u0000b" '())) "a b"))

(test-case "any text and any rows: the counts are UTF-16's, and the lines cover the text once"
  (random-seed 180)
  (for ([_ 200])
    (define s (string-append* (for/list ([_ (random 25)]) (list-ref '("a" "constraints " "\n" "\U0001F600" "\r\n" "\u05E9" "e\u0301") (random 7)))))
    (define n (string-length s))
    (define cuts (sort (remove-duplicates (for/list ([_ (random 5)]) (random (add1 n)))) <))
    (define rows (if (< (length cuts) 2) '() (for/list ([a (in-list cuts)] [b (in-list (cdr cuts))]) (run a (substring s a b)))))
    (define t (make-ax-text s rows))
    (define (units k) (quotient (bytes-length (let ([c (bytes-open-converter "platform-UTF-8" "platform-UTF-16")])
                                                (begin0 (let-values ([(b _n _s) (bytes-convert c (string->bytes/utf-8 (substring s 0 k)))]) b) (bytes-close-converter c)))) 2))
    (for ([i (in-range (add1 n))])
      (check-equal? (char->unit t i) (units i))
      (check-equal? (unit->char t (char->unit t i)) i)
      (define-values (a b) (line-range t (line-at t i)))
      (check-true (and (<= a i) (or (< i b) (= i b n))) (format "~s ~s ~a" s rows i)))
    (define ls (lines t))
    (check-equal? (caar ls) 0) (check-equal? (cdr (last ls)) n)
    (for ([x (in-list ls)] [y (in-list (cdr ls))]) (check-equal? (cdr x) (car y)))
    (for ([r (in-list rows)]) (check-not-false (assv (text-run-start r) ls) "a row starts a line"))))
