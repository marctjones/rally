#lang racket/base
;; The measures and the numbers of RTF that both writing and reading go by.
(provide twips one-line most-levels list-indent list-kinds)

(define twips 15)     ; in a logical pixel: 1440 to the inch
(define one-line 240)  ; \sl of a line that is as high as its letters need
(define most-levels 9)
(define list-indent 360)     ; 24 logical pixels a level, as a view has it
(define list-kinds '((decimal . 0) (upper-roman . 1) (lower-roman . 2) (upper-letter . 3) (lower-letter . 4) (bullet . 23)))
