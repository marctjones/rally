#lang racket/base
;; What an element style for a diagram may name (layer 4). In a module of its own, so that the theme has rules for a diagram without
;; loading one into every program (rally #642).
(require "../../mechanisms/style.rkt")
(provide diagram-style-names)
(define-style-names diagram #:parts (part hover selected detail line scroll-bar))
