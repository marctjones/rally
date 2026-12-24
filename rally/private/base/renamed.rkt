#lang racket/base
;; Names that are gone (layer 0): a program that still uses one gets a syntax error that names what to use instead.
;;
;;   (define-gone old-name "use new-name, a parameter")
(require (for-syntax racket/base))
(provide define-gone)
(define-syntax-rule (define-gone old advice)
  (define-syntax (old stx) (raise-syntax-error #f (string-append "is gone from Rally; " advice) stx)))

(module+ test
  (require rackunit syntax/macro-testing)
  (define-gone old-thing! "use new-thing")
  (check-exn #rx"old-thing!: is gone from Rally; use new-thing" (lambda () (convert-syntax-error (old-thing! 1))))
  (check-exn #rx"use new-thing" (lambda () (convert-syntax-error (map old-thing! '())))))
