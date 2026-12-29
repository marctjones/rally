#lang racket/base
;; The spelling service on the system's own checker (NSSpellChecker, ISpellChecker or Enchant), the
;; same checks on every OS, plus the test backend. Linux CI needs Enchant and an English dictionary.
(require rackunit racket/list rally/platform/spelling)

(define (spans ms) (for/list ([m (in-list ms)]) (cons (misspelling-start m) (misspelling-end m))))

(test-case "the system's checker finds a misspelled word and suggests the fix"
  (define text "I saw teh cat")
  (define found (check-spelling text #:language "en-US"))
  (check-equal? (spans found) '((6 . 9)))
  (check-not-false (member "the" (misspelling-suggestions (first found)))))

(test-case "the system's checker accepts a correct sentence"
  (check-equal? (check-spelling "The quick brown fox jumps over the lazy dog." #:language "en-US") '())
  (check-equal? (check-spelling "" #:language "en-US") '()))

(test-case "positions count characters, not bytes or UTF-16 units"
  ;; ü is two bytes in UTF-8; the emoji is two UTF-16 units: both come before the misspelling
  (define text (string-append "Grüße " (string (integer->char #x1F600)) " teh"))
  (define found (filter (lambda (m) (equal? (substring text (misspelling-start m) (misspelling-end m)) "teh"))
                        (check-spelling text #:language "en-US")))
  (check-equal? (spans found) '((8 . 11))))

(test-case "words are split alike on every system (#97)"
  (define (found text) (for/list ([m (in-list (check-spelling text #:language "en-US"))]) (substring text (misspelling-start m) (misspelling-end m))))
  (check-equal? (found "a well-knwon either/or thign") '("knwon" "thign"))
  (check-equal? (found "x2zq qzx.example.com file_nmae") '() "a digit, a full stop or an underscore: not a word to look up")
  (check-equal? (found "日本語 the ไทย") '())
  (check-equal? (found "don’t can't") '()))

(test-case "without a language a word of another one does not pass (#528)"
  (define (found text) (for/list ([m (in-list (check-spelling text))]) (substring text (misspelling-start m) (misspelling-end m))))
  ;; more than once: macOS has every dictionary at hand only after the first
  (for ([_ 3])
    (check-equal? (found "teh tea") '("teh"))
    (check-equal? (found "it is servd now") '("servd"))
    (check-equal? (found "gardn servd wrng") '("gardn" "servd" "wrng"))
    (check-equal? (found "The gardn opens at nine, and the tea is servd until four.") '("gardn" "servd"))
    (check-equal? (found "The quick brown fox jumps over the lazy dog.") '()))
  (check-not-false (member "the" (misspelling-suggestions (first (check-spelling "I saw teh cat")))))
  (check-equal? (spans (filter (lambda (m) (eq? (misspelling-kind m) 'misspelled)) (check-spelling (string-append (string (integer->char #x1F600)) " I saw teh cat")))) '((8 . 11))))

(when (eq? (system-type 'os) 'macosx)
  (test-case "macOS finds out the language of a text by itself, sentence by sentence"
    (define (found text) (for/list ([m (in-list (check-spelling text))]) (substring text (misspelling-start m) (misspelling-end m))))
    (for ([_ 2])
      (check-equal? (found "Das ist ein schöner Tag und wir gehn in den Garten.") '("gehn"))
      (check-equal? (found "The cat sat on the mat. Das Wetter ist heute sehr schön und wir gehn hinaus. The dog servd tea.") '("gehn" "servd")))))

;; Before, macOS ended the program: each check held an autorelease pool open while the other's opened and closed
(test-case "two threads check at the same time (#664)"
  (define text "The gardn opens at nine, and the tea is servd until four.")
  (define end (+ (current-inexact-monotonic-milliseconds) 1000))
  (define (check-on) (let loop ([all '()]) (if (< (current-inexact-monotonic-milliseconds) end) (loop (cons (spans (check-spelling text #:language "en-US")) all)) all)))
  (define results (make-vector 2 '()))
  (for-each thread-wait (for/list ([i 2]) (thread (lambda () (vector-set! results i (check-on))))))
  (for ([all (in-vector results)])
    (check-true (pair? all))
    (check-equal? (remove-duplicates all) '(((4 . 9) (40 . 45))))))

(test-case "a repeated word is told on every system, as a kind of its own (#98)"
  (define found (check-spelling "I saw the the cat" #:language "en-US"))
  (check-equal? (spans found) '((10 . 13)))
  (check-equal? (misspelling-kind (first found)) 'repeated)
  (check-equal? (misspelling-suggestions (first found)) '())
  (define both (check-spelling "teh teh" #:language "en-US"))
  (check-equal? (map misspelling-kind both) '(misspelled misspelled)))

(test-case "the system's checker lists English among its languages"
  (check-not-false (for/or ([l (in-list (spelling-languages))]) (regexp-match? #rx"^en" l))))

(test-case "a learned word is accepted until it is forgotten"
  (define word "Zxqvrallyplatformword")
  (learn-word! word #:language "en-US")
  (check-equal? (check-spelling word #:language "en-US") '())
  (forget-word! word #:language "en-US")
  (check-equal? (spans (check-spelling word #:language "en-US")) (list (cons 0 (string-length word)))))

(test-case "the test backend checks against its word list"
  (parameterize ([current-spelling-backend (make-test-spelling-backend '("I" "saw" "the" "cat" "don't"))])
    (define found (check-spelling "I saw teh cat, don’t I"))
    (check-equal? (spans found) '((6 . 9)))
    (check-equal? (misspelling-suggestions (first found)) '("the"))
    (learn-word! "teh")
    (check-equal? (check-spelling "teh") '())
    (forget-word! "teh")
    (check-equal? (length (check-spelling "teh")) 1)
    (check-equal? (spelling-languages) '("en-US"))))

(test-case "without suggestions the same words are found, and none has any (#518)"
  (define text "I saw teh teh cat, and and a hous. It is servd.")
  (define (same? . language)
    (define with (keyword-apply check-spelling (map (lambda (_) '#:language) language) language (list text)))
    (define without (keyword-apply check-spelling (append (map (lambda (_) '#:language) language) '(#:suggestions?)) (append language '(#f)) (list text)))
    (check-equal? (spans without) (spans with))
    (check-equal? (map misspelling-kind without) (map misspelling-kind with))
    (check-true (pair? with))
    (check-true (andmap null? (map misspelling-suggestions without))))
  (same? "en-US")
  (same?)
  (parameterize ([current-spelling-backend (make-test-spelling-backend '("I" "saw" "the" "cat"))]) (same?))
  ;; a backend that knows nothing of it
  (parameterize ([current-spelling-backend
                  (make-spelling-backend #:name 'own #:check (lambda (text lang) (list (misspelling 0 1 '("we")))) #:languages (lambda () '())
                                         #:learn! void #:forget! void)])
    (same?)
    (check-equal? (misspelling-suggestions (first (check-spelling text))) '("we"))))
