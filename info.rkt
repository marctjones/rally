#lang info
;; canopy: a widget toolkit for Racket, drawn through racket/draw. It requires nothing of
;; Rackmac; Rackmac depends on it. Working name until it is published.
(define collection "canopy")
(define deps '("base" "gui-lib" "draw-lib" "rackmac-text"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "A widget toolkit for racket/gui canvases, drawn through racket/draw: inline input methods first")
(define pkg-authors '("marctjones"))
(define license 'MIT)
