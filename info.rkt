#lang info
;; Rally (owner's name, 2026-12-20): a widget toolkit for Racket, drawn through racket/draw. It requires nothing of
;; Rackmac; Rackmac depends on it.
(define collection "rally")
(define deps '("base" "gui-lib" "draw-lib" "rackmac-text"))
(define build-deps '("rackunit-lib" "compiler-lib" "rackcheck-lib" "scribble-lib" "racket-doc" "draw-doc"))
(define scribblings '(("scribblings/rally.scrbl" (multi-page) ("GUI Libraries"))))
(define pkg-desc "A widget toolkit for racket/gui canvases, drawn through racket/draw: inline input methods first")
(define pkg-authors '("marctjones"))
(define license 'MIT)
