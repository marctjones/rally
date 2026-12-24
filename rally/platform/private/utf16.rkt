#lang racket/base
;; UTF-16LE, the encoding of Windows' wide strings, without iconv (Windows builds may lack it).
(require (rename-in racket/contract/base [-> c->]) ffi/unsafe)
(provide (contract-out
          [string->utf16le (c-> string? bytes?)]
          [utf16le->string (c-> bytes? string?)]
          [utf16-pointer (->* (string?) (#:extra-nul? boolean?) cpointer?)]))

(define (string->utf16le s)
  (define out (open-output-bytes))
  (define (unit! u) (write-bytes (integer->integer-bytes u 2 #f #f) out))
  (for ([ch (in-string s)])
    (define cp (char->integer ch))
    (cond
      [(< cp #x10000) (unit! cp)]
      [else (define v (- cp #x10000))
            (unit! (+ #xD800 (arithmetic-shift v -10)))
            (unit! (+ #xDC00 (bitwise-and v #x3FF)))]))
  (get-output-bytes out))

(define (utf16le->string bs)
  (define n (quotient (bytes-length bs) 2))
  (define (unit i) (integer-bytes->integer bs #f #f (* 2 i) (* 2 (add1 i))))
  (define out (open-output-string))
  (let loop ([i 0])
    (when (< i n)
      (define u (unit i))
      (cond
        [(and (<= #xD800 u #xDBFF) (< (add1 i) n) (<= #xDC00 (unit (add1 i)) #xDFFF))
         (write-char (integer->char (+ #x10000 (arithmetic-shift (- u #xD800) 10) (- (unit (add1 i)) #xDC00))) out)
         (loop (+ i 2))]
        [(<= #xD800 u #xDFFF) (write-char #\uFFFD out) (loop (add1 i))]   ; a lone surrogate
        [else (write-char (integer->char u) out) (loop (add1 i))])))
  (get-output-string out))

;; A NUL-terminated copy in raw memory (free it); #:extra-nul? ends it with a second NUL, for the
;; lists of names some Windows calls take.
(define (utf16-pointer s #:extra-nul? [extra? #f])
  (define bs (bytes-append (string->utf16le s) (if extra? #"\0\0\0\0" #"\0\0")))
  (define p (malloc (bytes-length bs) 'raw))
  (memcpy p bs (bytes-length bs))
  p)

(module+ test
  (require rackunit)
  (for ([s (list "" "abc" "Grüße" (string #\a (integer->char #x1F600) #\b))])
    (check-equal? (utf16le->string (string->utf16le s)) s))
  (check-equal? (string->utf16le "A") #"A\0"))
