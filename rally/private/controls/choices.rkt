#lang racket/base
;; What the controls that offer one of some values share (layer 4): choice and radio-group (rally #699).
(provide the-first first-if-none default-label)

;; #:selected when it is not given: the first of the choices
(define the-first (string->uninterned-symbol "the-first"))
(define (first-if-none given choices)
  (cond [(not (eq? given the-first)) given] [(pair? choices) (car choices)] [else #f]))

;; #:label when it is not given. A text is shown as it is
(define (default-label v) (if (string? v) v (format "~a" v)))
