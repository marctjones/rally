#lang racket/base
(require "../../rally/main.rkt")
(provide open-window*)
(define (open-window*)
  (open-window (column #:padding 12 (text "Hello")) #:title "Hello" #:width 300 #:height 200))
(module+ main (void (open-window*)) (wait-for-windows))
