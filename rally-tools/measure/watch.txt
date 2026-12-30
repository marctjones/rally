#lang racket/base
;; for first.rkt: whether a window has handed over a frame. Its requires are resolved when it is compiled, so that loading it late brings no compile-time code
(require "api-watch.rkt")
(provide shown?)
(define (shown?) (for/or ([w (all-windows)]) (pair? (native-window-frame-times w))))
