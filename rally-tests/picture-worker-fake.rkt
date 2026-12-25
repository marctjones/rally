#lang racket/base
;; A program in the place of the one that decodes pictures, for rally-pictures-test.rkt: the file says what it does wrong.
;; Its pictures are 1 high, and as wide as the number of the pictures it had so far.
(define in (current-input-port)) (define out (current-output-port))
(define (say . ns) (for ([n (in-list ns)]) (write-bytes (integer->integer-bytes n 4 #f #t) out)) (flush-output out))
(define (good n) (say n 1 n) (write-bytes (make-bytes (* 4 n) 255) out) (flush-output out))
(module+ main
  (let loop ([n 1])
    (define head (read-bytes 12 in))
    (unless (eof-object? head)
      (define file (read-bytes (integer-bytes->integer head #f #t 0 4) in))
      (case file
        [(#"crash") (exit 1)]
        [(#"hang") (sleep 1000)]
        [(#"half") (say 10 10 100) (exit 0)]
        [(#"lie about the size") (say 10 10 7)]
        [(#"more than allowed") (say 60000 60000 (- (expt 2 32) 1))]
        [(#"talk") (write-bytes (make-bytes 300000 65) (current-error-port)) (good n)]
        [else (good n)])
      (loop (add1 n)))))
