#lang racket/base
;; The shaper moved to ../pango-text.rkt (layer 0: Pango through racket/draw, no window system), so that the
;; modules that draw labels can reach it. This name stays until the text view is merged (rally #164).
(require "../pango-text.rkt")
(provide (all-from-out "../pango-text.rkt"))
