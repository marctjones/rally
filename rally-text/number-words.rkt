#lang racket/base
;; Numbers as a list's items show them (lists.rkt, rally #435), and read back from there.
(require racket/string)
(provide counting-markers number->marker marker->number)

(define counting-markers '(decimal lower-letter upper-letter lower-roman upper-roman))

(define (number->marker n marker)
  (case marker
    [(lower-letter) (if (> n 0) (letters n) (number->string n))]
    [(upper-letter) (if (> n 0) (string-upcase (letters n)) (number->string n))]
    [(lower-roman) (if (< 0 n 4000) (roman n) (number->string n))]
    [(upper-roman) (if (< 0 n 4000) (string-upcase (roman n)) (number->string n))]
    [else (number->string n)]))
;; a to z, then aa, ab and on, as browsers count
(define (letters n)
  (let loop ([n n] [out '()])
    (if (= n 0)
        (list->string out)
        (let-values ([(q r) (quotient/remainder (sub1 n) 26)]) (loop q (cons (integer->char (+ 97 r)) out))))))
(define roman-parts
  '((1000 . "m") (900 . "cm") (500 . "d") (400 . "cd") (100 . "c") (90 . "xc") (50 . "l") (40 . "xl") (10 . "x") (9 . "ix") (5 . "v") (4 . "iv") (1 . "i")))
(define (roman n)
  (string-append*
   (let loop ([n n] [parts roman-parts])
     (cond [(= n 0) '()]
           [(>= n (caar parts)) (cons (cdar parts) (loop (- n (caar parts)) parts))]
           [else (loop n (cdr parts))]))))

;; The number that s is in this way of counting, or #f.
(define (marker->number s marker)
  (define n
    (case marker
      [(decimal) (and (regexp-match? #px"^[0-9]{1,6}$" s) (string->number s 10))]
      [(lower-letter upper-letter)
       (and (regexp-match? #px"^[A-Za-z]{1,3}$" s)
            (for/fold ([n 0]) ([ch (in-string (string-downcase s))]) (+ (* 26 n) (- (char->integer ch) 96))))]
      [else
       (and (regexp-match? #px"^[ivxlcdmIVXLCDM]{1,15}$" s)
            (let loop ([s (string-downcase s)] [parts roman-parts] [n 0])
              (cond [(string=? s "") n]
                    [(null? parts) #f]
                    [(string-prefix? s (cdar parts)) (loop (substring s (string-length (cdar parts))) parts (+ n (caar parts)))]
                    [else (loop s (cdr parts) n)])))]))
  (and n (equal? (number->marker n marker) s) n))
