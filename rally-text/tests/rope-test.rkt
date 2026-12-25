#lang racket/base
;; Layer 1 against a plain-string oracle, with chunks small enough (16 to 24 bytes) that short random
;; strings split, merge and rotate the tree; every edit is followed by the invariant check.
(require rackunit racket/list "../rope.rkt" "gen.rkt")

(define (check-agrees t s where)
  (check-equal? (rope-invariant-errors t) '() where)
  (check-equal? (rope->string t) s where)
  (check-equal? (rope-length t) (string-length s) where)
  (check-equal? (rope-byte-length t) (bytes-length (string->bytes/utf-8 s)) where)
  (check-equal? (rope-line-count t) (length (string-lines s)) where))

(test-case "the empty text"
  (check-equal? (rope-length empty-rope) 0)
  (check-equal? (rope-line-count empty-rope) 1)
  (check-equal? (rope-line->offset empty-rope 1) 0)
  (check-equal? (rope-line-end empty-rope 1) 0)
  (check-equal? (rope->string (rope-insert empty-rope 0 "x")) "x"))

(test-case "line endings stay as the file has them; \\r\\n is one break, a lone \\r is none"
  (define t (string->rope "one\r\ntwo\rstill two\nthree"))
  (check-equal? (rope-line-count t) 3)
  (check-equal? (rope-line-string t 1) "one")
  (check-equal? (rope-line-string t 2) "two\rstill two")
  (check-equal? (rope-line-string t 3) "three")
  (check-equal? (rope->string t) "one\r\ntwo\rstill two\nthree"))

(test-case "the lines of every stretch, with either line break"
  (define t (string->rope "one\r\n\r\ntw\ro\n\n\u00e9nd"))
  (for* ([a (in-range (add1 (rope-length t)))] [b (in-range a (add1 (rope-length t)))])
    (check-equal? (rope-lines-in t a b)
                  (for/list ([line (in-range (rope-offset->line t a) (add1 (rope-offset->line t b)))])
                    (vector line (rope-line->offset t line) (rope-line-end t line)))
                  (format "~a to ~a" a b)))
  (check-equal? (rope-lines-in empty-rope 0 0) (list (vector 1 0 0)))
  (check-exn exn:fail:contract? (lambda () (rope-lines-in t 0 100))))

(test-case "a stretch is a sound text of its own, and one text goes into another, as strings do"
  (parameterize ([rope-chunk-max 16])
    (run-property "slice and put" #:runs 600
      (lambda (rng run)
        (define-values (s new) (values (random-text-string rng 90) (random-text-string rng (if (zero? (random 2 rng)) 4 90))))
        (define-values (t len) (values (string->rope s) (string-length s)))
        (define-values (p q) (values (random-pos rng len) (random-pos rng len)))
        (define-values (from to) (values (min p q) (max p q)))
        (check-agrees (rope-slice t from to) (substring s from to) "slice")
        (check-agrees (rope-put t from to (string->rope new)) (oracle-replace s from to new) "put")
        (check-equal? (rope->string t) s "the text itself stays")))))

(test-case "a snapshot is the old value"
  (define t (string->rope "hello world"))
  (define t2 (rope-replace t 0 5 "goodbye"))
  (check-equal? (rope->string t) "hello world")
  (check-equal? (rope->string t2) "goodbye world"))

(test-case "bytes that are not UTF-8 are replaced, or refused"
  (define bad (bytes-append #"ok " (bytes #xff #xfe) #" fine"))
  (check-equal? (rope->string (bytes->rope bad)) "ok �� fine")
  (check-exn #rx"not UTF-8" (lambda () (bytes->rope bad #:invalid 'error))))

(test-case "a range outside the text is refused"
  (check-exn exn:fail:contract? (lambda () (rope-replace (string->rope "abc") 2 4 "")))
  (check-exn exn:fail:contract? (lambda () (rope-line->offset (string->rope "abc") 2))))

(define (lookups-agree t s where)
  (for ([off (in-range (add1 (string-length s)))])
    (check-equal? (rope-offset->line t off) (add1 (for/sum ([c (in-string s 0 off)]) (if (char=? c #\newline) 1 0))) where)
    (check-equal? (rope-offset->byte t off) (bytes-length (string->bytes/utf-8 (substring s 0 off))) where))
  (for ([line (in-range 1 (add1 (rope-line-count t)))])
    (check-equal? (rope-line->offset t line) (line-start s line) where)
    (check-equal? (rope-line-end t line) (line-end s line) where))
  (unless (string=? s "")
    (define a (random (string-length s)))
    (define b (+ a (random (add1 (- (string-length s) a)))))
    (check-equal? (rope-lines-in t a b)
                  (for/list ([line (in-range (rope-offset->line t a) (add1 (rope-offset->line t b)))])
                    (vector line (line-start s line) (line-end s line)))
                  where)
    (check-equal? (rope-ref-string t a b) (substring s a b) where)
    (check-equal? (rope-char-ref t a) (string-ref s a) where)))

(test-case "random edits agree with a string, at every chunk size"
  (for ([chunk (in-list '(16 24 64))])
    (parameterize ([rope-chunk-max chunk])
      (run-property (format "rope edits, chunks of ~a" chunk) #:runs 60
        (lambda (rng run)
          (define s0 (random-text-string rng 150))
          (let loop ([t (if (zero? (random 2 rng)) (string->rope s0) (bytes->rope (string->bytes/utf-8 s0)))]
                     [s s0] [step 0])
            (define where (format "chunks ~a, run ~a, step ~a" chunk run step))
            (check-agrees t s where)
            (when (zero? (modulo step 5)) (lookups-agree t s where))
            (when (< step 40)
              (define e (random-edit rng (string-length s)))
              (loop (apply rope-replace t e) (apply oracle-replace s e) (add1 step)))))))))

(test-case "appending agrees with string-append and keeps the tree sound"
  (parameterize ([rope-chunk-max 16])
    (run-property "append" #:runs 100
      (lambda (rng run)
        (define a (random-text-string rng 80))
        (define b (random-text-string rng 80))
        (define t (rope-append (string->rope a) (string->rope b)))
        (check-equal? (rope->string t) (string-append a b))
        (check-equal? (rope-invariant-errors t) '())))))

(test-case "a long text stays shallow and its chunks stay in bounds"
  (parameterize ([rope-chunk-max 64])
    (define s (apply string-append (for/list ([i 2000]) (format "line ~a\n" i))))
    (define t (string->rope s))
    (check-equal? (rope-invariant-errors t) '())
    (check-true (<= (rope-depth t) (* 1.45 (log (rope-leaf-count t) 2)) ) "AVL height bound")
    ;; Typing at the end, a character at a time.
    (define typed (for/fold ([t t]) ([c (in-string "typed at the end of the text")])
                    (rope-insert t (rope-length t) (string c))))
    (check-equal? (rope->string typed) (string-append s "typed at the end of the text"))
    (check-equal? (rope-invariant-errors typed) '())
    (check-equal? (rope-line-string typed 2001) "typed at the end of the text")))

(test-case "an edit outside the text names the function that was called (#161)"
  (define t (string->rope "abc"))
  (check-exn #rx"^rope-replace:" (lambda () (rope-replace t 2 4 "x")))
  (check-exn #rx"^rope-insert:" (lambda () (rope-insert t 4 "x")))
  (check-exn #rx"^rope-delete:" (lambda () (rope-delete t 2 4))))
