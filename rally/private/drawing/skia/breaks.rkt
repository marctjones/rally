#lang racket/base
;; Where a text can be parted, by the ICU that Skia carries (layer 0; rally #877): words, sentences and lines, as UAX 29 and UAX 14 have them, with
;; its dictionaries for the scripts that write no spaces. native/rally-skia/src/breaks.rs.
;;
;;   (text-breaks kind s)   kind: 'word, 'sentence or 'line -> a vector of the boundaries in s, characters, rising, 0 and the length among them;
;;                          for 'word each is followed by whether the stretch that ends there is a word. #f where there is no library
(require ffi/vector "library.rkt")
(provide text-breaks)      ; loaded late, so a plain name (base/late.rkt)

(define (text-breaks kind s)
  (define each (if (eq? kind 'word) 2 1))
  (define out (make-u32vector (* each (+ 2 (string-length s)))))
  (define n (if rs-breaks (rs-breaks (case kind [(word) 0] [(sentence) 1] [(line) 2]) (string->bytes/utf-8 s) #"" out) -1))
  (and (>= n 0)
       (for/vector #:length (* each n) ([i (in-range (* each n))])
         (define v (u32vector-ref out i))
         (if (and (= each 2) (odd? i)) (= v 1) v))))
