#lang racket/base
;; raco exe writes every module as a directory of modules, also one that has no submodules and is alone in it. Racket keeps the whole
;; directory of such a module for as long as the program runs, with all the syntax that only compiling needs: about 30 MB for a small
;; window (rally #652). A module that stands by itself is let go of once it is declared. So the directory around a lone module is
;; taken away, which here is to write blanks over it: the reader passes over them, and nothing in the file changes its place.
(require racket/contract/base racket/file)
(provide (contract-out [unwrap-lone-modules! (-> path-string? exact-nonnegative-integer?)]
                       [lone-module-wrappers (-> bytes? (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)))]))

;; What Racket writes before a compiled module: #~, its version and its machine, each after its length
(define (counted bs) (bytes-append (bytes (bytes-length bs)) bs))
(define head
  (bytes-append #"#~" (counted (string->bytes/utf-8 (version))) (counted (string->bytes/utf-8 (symbol->string (system-type 'target-machine))))))
;; A directory: D, how many modules, and for each the length of its name, the name, its place and size, and two places of others.
;; One module, with the empty name, lies right behind.
(define directory (bytes-append head #"D"))
(define wrapper-size (+ (bytes-length directory) (* 6 4)))
(define module-start (bytes-append head #"B"))

;; -> the start and the end of each directory in `code` that holds one module and nothing else
(define (lone-module-wrappers code)
  (define in (open-input-bytes code))
  ;; an expression, such as the one that starts the program, comes in a directory too, and has to stay in it
  (define (module-at? at)
    (file-position in at)
    (compiled-module-expression? (parameterize ([read-accept-compiled #t] [read-on-demand-source #t]) (read in))))
  (define (number at) (integer-bytes->integer code #f #f at (+ at 4)))
  (for*/list ([found (in-list (regexp-match-positions* (byte-regexp (regexp-quote directory)) code))]
              [start (in-value (car found))] [end (in-value (+ start wrapper-size))]
              #:when (<= (+ end (bytes-length module-start)) (bytes-length code))
              #:when (for/and ([k (in-naturals)] [expected (in-list (list 1 0 wrapper-size #f 0 0))])
                       (or (not expected) (= expected (number (+ (cdr found) (* 4 k))))))
              #:when (equal? (subbytes code end (+ end (bytes-length module-start))) module-start)
              #:when (module-at? end))
    (cons start end)))

;; -> how many it unwrapped in the executable
(define (unwrap-lone-modules! executable)
  (define wrappers (lone-module-wrappers (file->bytes executable)))
  (call-with-output-file executable #:exists 'update
    (lambda (out)
      (for ([w (in-list wrappers)])
        (file-position out (car w))
        (write-bytes (make-bytes (- (cdr w) (car w)) (char->integer #\space)) out))))
  (length wrappers))
