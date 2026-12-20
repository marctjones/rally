#lang racket/base
;; canopy: a widget toolkit for Racket, drawn through racket/draw, with no dependency on Rackmac.
;; Its first piece is inline input-method composition for any racket/gui canvas (input-method.rkt);
;; Rackmac's own drawn controls (rackmac/ui/controls/) are to move here.
(require "input-method.rkt")
(provide (all-from-out "input-method.rkt"))
