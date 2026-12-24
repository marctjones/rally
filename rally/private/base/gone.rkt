#lang racket/base
;; Names a public module no longer has (layer 0; rally-tools/surface.rktd, "gone"). A program that uses one does not compile, and
;; the error says what to write instead.
;;
;;   (provide-gone [old "what to write instead"] ...)
(require (for-syntax racket/base))
(provide provide-gone)
(define-syntax-rule (provide-gone [old instead] ...)
  (begin (define-syntax (old stx) (raise-syntax-error 'old (string-append "is gone from Rally; use " (quote instead)) stx)) ...
         (provide old ...)))
