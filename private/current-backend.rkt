#lang racket/base
;; The drawing backend in use (layer 0). It is chosen before the first window, picture or paragraph and stays: what one
;; backend shaped another cannot draw.
(require racket/contract/base "drawing-backend.rkt" "../cairo/backend.rkt")
(provide (contract-out [current-drawing-backend (parameter/c drawing-backend?)]))
(define current-drawing-backend (make-parameter cairo-backend))
