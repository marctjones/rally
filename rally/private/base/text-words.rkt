#lang racket/base
;; What a word is (rally #469, #877): to the keys that go or delete by word, to a click that selects one and to completions, in every editor of text.
;;
;;   (word-forward t pos [rule])  (word-back t pos [rule])   the end of the word at pos or after it, and the start of the one at it or before it
;;   (word-range t pos [rule])      -> from, to: the word at pos, or the run of spaces or of other characters, within its line
;;   (sentence-range t pos)         -> from, to: the sentence at pos with the spaces after it, within its line
;;
;;   rule: 'unicode       Unicode's words (UAX 29), which know Chinese, Japanese and Thai by their dictionaries: "don't", "snake_case" and "1,234.5"
;;                        are one word each, "foo.bar" and "a-b" two
;;         'programmer    letters, digits and the marks on them, "_" and "'": a run of them is a word, in any script
;;         a procedure    whether a character is of a word, for a program with words of its own
;;
;; Unicode's boundaries come from the library that draws, which is above this layer: set-text-breaks! is how it says what gives them
;; (drawing/current-backend.rkt). Without it 'unicode is 'programmer, and a sentence is its line.
(require "text-lib.rkt" (only-in "contract.rkt" or/c procedure-arity-includes/c))
(provide word-char? word-rule/c word-forward word-back word-range sentence-range set-text-breaks!)

(define word-rule/c (or/c 'unicode 'programmer (procedure-arity-includes/c 1)))

;; ---- by the character -----------------------------------------------------------------------------

(define (word-char? c) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\_ #\')) (memq (char-general-category c) '(mn mc me))))
(define (char-rule rule) (if (procedure? rule) rule word-char?))
(define ((reader t) p) (rope-char-ref t p))
(define (forward-by-char t pos in-word?)
  (define n (rope-length t)) (define ch (reader t))
  (let* ([p (let skip ([p pos]) (if (and (< p n) (not (in-word? (ch p)))) (skip (add1 p)) p))])
    (let on ([p p]) (if (and (< p n) (in-word? (ch p))) (on (add1 p)) p))))
(define (back-by-char t pos in-word?)
  (define ch (reader t))
  (let* ([p (let skip ([p pos]) (if (and (> p 0) (not (in-word? (ch (sub1 p))))) (skip (sub1 p)) p))])
    (let on ([p p]) (if (and (> p 0) (in-word? (ch (sub1 p)))) (on (sub1 p)) p))))
(define (range-by-char t at in-word?)
  (define n (rope-length t)) (define ch (reader t))
  (define (kind c) (cond [(char=? c #\newline) 'break] [(in-word? c) 'word] [(char-whitespace? c) 'space] [else 'other]))
  (define k (kind (ch at)))
  (values (let loop ([p at]) (if (and (> p 0) (eq? k (kind (ch (sub1 p))))) (loop (sub1 p)) p))
          (let loop ([p at]) (if (and (< p n) (eq? k (kind (ch p)))) (loop (add1 p)) p))))

;; ---- by Unicode's boundaries ------------------------------------------------------------------------

;; kind, a string -> a vector of its boundaries, rising, 0 and the length among them, or #f where nothing can tell. For 'word each is followed
;; by whether the stretch that ends there is a word. kind: 'word or 'sentence
(define text-breaks (lambda (_kind _s) #f))
(define (set-text-breaks! proc) (set! text-breaks proc))

;; The answers for the last lines asked, the latest first: one double click asks for its line several times, and carets often share one.
(struct answer (kind line breaks))
(define kept '())
(define most-kept 8)
(define most-letters 200000)     ; that the lines behind the first may have together
(define (breaks-of kind line)
  (define had (for/first ([a (in-list kept)] #:when (and (eq? kind (answer-kind a)) (equal? line (answer-line a)))) a))
  (cond
    [had (answer-breaks had)]
    [else
     (define breaks (text-breaks kind line))
     (when breaks
       (set! kept (cons (answer kind line breaks)
                        (let loop ([as kept] [n 1] [letters 0])
                          (define more (if (null? as) 0 (+ letters (string-length (answer-line (car as))))))
                          (if (or (null? as) (= n most-kept) (> more most-letters)) '() (cons (car as) (loop (cdr as) (add1 n) more)))))))
     breaks]))

;; Line i of t: where it starts, and its text without the "\n"
(define (line-of t i)
  (define start (rope-line->offset t i))
  (values start (rope-ref-string t start (if (= i (rope-line-count t)) (rope-length t) (sub1 (rope-line->offset t (add1 i)))))))

;; The words of line i one after another, each as (what from to), its ends in t, until what gives something: that, #f, or 'untold where the
;; boundaries are not known.
(define (find-word t i way what)
  (define-values (start line) (line-of t i))
  (define v (if (string=? line "") #() (breaks-of 'word line)))
  (cond
    [(not v) 'untold]
    [else
     (define n (quotient (vector-length v) 2))
     (for/or ([k (if (eq? way 'forward) (in-range 1 n) (in-range (sub1 n) 0 -1))] #:when (vector-ref v (add1 (* 2 k))))
       (what (+ start (vector-ref v (* 2 (sub1 k)))) (+ start (vector-ref v (* 2 k)))))]))

(define (word-forward t pos [rule 'unicode])
  (define last-line (rope-line-count t))
  (define found
    (and (eq? rule 'unicode)
         (let next ([i (rope-offset->line t pos)])
           (or (find-word t i 'forward (lambda (_from to) (and (> to pos) to)))
               (if (= i last-line) (rope-length t) (next (add1 i)))))))
  (if (exact-integer? found) found (forward-by-char t pos (char-rule rule))))
(define (word-back t pos [rule 'unicode])
  (define found
    (and (eq? rule 'unicode)
         (let next ([i (rope-offset->line t pos)])
           (or (find-word t i 'back (lambda (from _to) (and (< from pos) from)))
               (if (= i 1) 0 (next (sub1 i)))))))
  (if (exact-integer? found) found (back-by-char t pos (char-rule rule))))

;; The character that a place is at: the one after it, or the last one of its line; #f in an empty line.
(define (at-character t pos)
  (define (there? p) (and (< -1 p (rope-length t)) (not (char=? (rope-char-ref t p) #\newline))))
  (cond [(there? pos) pos] [(there? (sub1 pos)) (sub1 pos)] [else #f]))

(define (word-range t pos [rule 'unicode])
  (define at (at-character t pos))
  (define-values (start line) (if (and at (eq? rule 'unicode)) (line-of t (rope-offset->line t at)) (values 0 #f)))
  (define v (and line (breaks-of 'word line)))
  (cond
    [(not at) (values pos pos)]
    [(not v) (range-by-char t at (char-rule rule))]
    [else
     (define n (quotient (vector-length v) 2))
     (define (place k) (vector-ref v (* 2 k)))
     ;; stretch k is from boundary k-1 to boundary k
     (define (kind k) (cond [(vector-ref v (add1 (* 2 k))) 'word] [(char-whitespace? (string-ref line (place (sub1 k)))) 'space] [else 'other]))
     (define k (for/first ([k (in-range 1 n)] #:when (> (place k) (- at start))) k))
     ;; each word is one stretch, but each sign and some spaces are stretches of their own
     (define-values (first-one last-one)
       (cond [(eq? (kind k) 'word) (values k k)]
             [else (values (let loop ([j k]) (if (and (> j 1) (eq? (kind (sub1 j)) (kind k))) (loop (sub1 j)) j))
                           (let loop ([j k]) (if (and (< (add1 j) n) (eq? (kind (add1 j)) (kind k))) (loop (add1 j)) j)))]))
     (values (+ start (place (sub1 first-one))) (+ start (place last-one)))]))

(define (sentence-range t pos)
  (define at (at-character t pos))
  (cond
    [(not at) (values pos pos)]
    [else
     (define-values (start line) (line-of t (rope-offset->line t at)))
     (define v (or (breaks-of 'sentence line) (vector 0 (string-length line))))
     (define k (for/first ([k (in-range 1 (vector-length v))] #:when (> (vector-ref v k) (- at start))) k))
     (values (+ start (vector-ref v (sub1 k))) (+ start (vector-ref v k)))]))
