#lang racket/base
;; What a word is (rally #469): to the keys that go or delete by word, to a click that selects one and to completions, in every editor of text.
;; Letters, digits and the marks on them, "_" and "'": "don't" and "snake_case" are one word each.
;;
;;   (word-forward t pos)  (word-back t pos)   the end of the word at pos or after it, and the start of the one at it or before it
;;   (word-range t pos)                        -> from, to: the word at pos, or the run of spaces or of other characters, within its line
(require "text-lib.rkt")
(provide word-char? word-forward word-back word-range)

(define (word-char? c) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\_ #\')) (memq (char-general-category c) '(mn mc me))))
(define ((reader t) p) (rope-char-ref t p))
(define (word-forward t pos)
  (define n (rope-length t)) (define ch (reader t))
  (let* ([p (let skip ([p pos]) (if (and (< p n) (not (word-char? (ch p)))) (skip (add1 p)) p))])
    (let on ([p p]) (if (and (< p n) (word-char? (ch p))) (on (add1 p)) p))))
(define (word-back t pos)
  (define ch (reader t))
  (let* ([p (let skip ([p pos]) (if (and (> p 0) (not (word-char? (ch (sub1 p))))) (skip (sub1 p)) p))])
    (let on ([p p]) (if (and (> p 0) (word-char? (ch (sub1 p)))) (on (sub1 p)) p))))
;; The word at pos, or the run of spaces or of other characters, within its line.
(define (word-range t pos)
  (define n (rope-length t)) (define ch (reader t))
  (define (kind c) (cond [(char=? c #\newline) 'break] [(word-char? c) 'word] [(char-whitespace? c) 'space] [else 'other]))
  (define at (cond [(and (< pos n) (not (char=? (ch pos) #\newline))) pos]
                   [(and (> pos 0) (not (char=? (ch (sub1 pos)) #\newline))) (sub1 pos)]
                   [else #f]))
  (cond
    [(not at) (values pos pos)]
    [else
     (define k (kind (ch at)))
     (values (let loop ([p at]) (if (and (> p 0) (eq? k (kind (ch (sub1 p))))) (loop (sub1 p)) p))
             (let loop ([p at]) (if (and (< p n) (eq? k (kind (ch p)))) (loop (add1 p)) p)))]))
