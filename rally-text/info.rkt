#lang info
;; rally-text (#122): the text model that Rally's fields and text view edit, and Rackmac's documents. racket/base only.
(define scribblings '(("scribblings/rally-text.scrbl" (multi-page) ("Data Structures"))))
;; The benchmarks are run by hand (`racket rally-text/bench/bench.rkt`), and an install needs no tests.
(define compile-omit-paths '("bench" "tests"))
(define test-omit-paths '("bench"))
