#lang racket/base
;; The program that decodes pictures for another (rally #445): rally/pictures starts it in the system's sandbox (host/picture-worker.rkt).
;; It takes one picture after the other until its input ends. Numbers are four bytes, the highest first; "most" is eight.
;;
;;   in    the length of the file, the most pixels it may have, and the file
;;   out   wide, high, and the pixels as a picture stores them; 0 pixels follow one that is too large, and one that can't be read is 0, 0
;;
;; It has nothing of Rally but the library's functions, so that it starts quickly.
(require (only-in "skia/library.rkt" rs-decode))
(provide main)

(define (main)
  (define in (current-input-port)) (define out (current-output-port))
  (define (say n) (write-bytes (integer->integer-bytes n 4 #f #t) out))
  (let loop ()
    (define head (read-bytes 12 in))
    (unless (eof-object? head)
      (define file (read-bytes (integer-bytes->integer head #f #t 0 4) in))
      (define most (integer-bytes->integer head #f #t 4 12))
      (define-values (wide high pixels) (rs-decode (if (eof-object? file) #"" file) most))
      (say wide) (say high) (say (quotient (bytes-length pixels) 4))
      (write-bytes pixels out)
      (flush-output out)
      (loop))))

(module+ main (main))
