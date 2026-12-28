#lang racket/base
;; The words of HTML and CSS that both writing and reading go by.
(provide list-types border-names)

(define list-types '((decimal . "1") (lower-letter . "a") (upper-letter . "A") (lower-roman . "i") (upper-roman . "I")))
(define border-names '((border-top . "border-top") (border-end . "border-right") (border-bottom . "border-bottom") (border-start . "border-left")))
