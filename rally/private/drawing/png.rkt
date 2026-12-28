#lang racket/base
;; A PNG file's bytes from pixels (layer 0), in plain Racket: how a picture shows itself where Racket shows values as images, a
;; manual or DrRacket, whatever Rally draws with. gfx.rkt's write-picture is the faster one, for files.
;;
;;   (png-bytes w h pixels)   pixels: red, green, blue and alpha, a byte each, row by row
;;   (png-chunk type data)    one part of such a file, as its bytes
(require "../base/contract.rkt" file/gzip)
(provide (contract-out [png-bytes (-> exact-positive-integer? exact-positive-integer? bytes? bytes?)]
                       [png-chunk (-> bytes? bytes? bytes?)]))

(define crc-table
  (for/vector ([n (in-range 256)])
    (for/fold ([c n]) ([_ (in-range 8)]) (if (odd? c) (bitwise-xor #xEDB88320 (arithmetic-shift c -1)) (arithmetic-shift c -1)))))
(define (crc bs)
  (bitwise-xor #xFFFFFFFF
               (for/fold ([c #xFFFFFFFF]) ([b (in-bytes bs)])
                 (bitwise-xor (vector-ref crc-table (bitwise-and 255 (bitwise-xor c b))) (arithmetic-shift c -8)))))
(define (adler bs)
  (define-values (a b) (for/fold ([a 1] [b 0]) ([v (in-bytes bs)]) (let ([a (modulo (+ a v) 65521)]) (values a (modulo (+ b a) 65521)))))
  (+ (* 65536 b) a))
(define (u32 n) (integer->integer-bytes n 4 #f #t))
(define (png-chunk type data)
  (define body (bytes-append type data))
  (bytes-append (u32 (bytes-length data)) body (u32 (crc body))))

(define (png-bytes w h pixels)
  (define rows (open-output-bytes))
  (for ([y (in-range h)])
    (write-byte 0 rows)                                       ; a row that is not a difference from another
    (write-bytes pixels rows (* 4 w y) (* 4 w (add1 y))))
  (define raw (get-output-bytes rows))
  (define packed (open-output-bytes))
  (deflate (open-input-bytes raw) packed)
  (bytes-append #"\211PNG\r\n\32\n"
                (png-chunk #"IHDR" (bytes-append (u32 w) (u32 h) (bytes 8 6 0 0 0)))      ; 8 bits each, with alpha
                (png-chunk #"IDAT" (bytes-append (bytes #x78 #x9C) (get-output-bytes packed) (u32 (adler raw))))
                (png-chunk #"IEND" #"")))
