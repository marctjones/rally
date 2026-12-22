#lang info
;; rally-racket-draw (#353): what Racket's own libraries make, shown in Rally: picts, plots and coloured #lang code. It may
;; use racket/draw, which Rally's public names do not. Until the repository splits into packages (#1) it ships inside the
;; rally package and loads Rally by path, so a process has one copy of it; rally's info.rkt leaves it out of what it
;; compiles, so that rally does not depend on the libraries below.
(define collection "rally-racket-draw")
(define version "0.6.1")   ; beta, as Rally is
(define deps '("base" "draw-lib" "pict-lib" "plot-lib" "syntax-color-lib"))
(define build-deps '("rackunit-lib" "scribble-lib" "racket-doc" "pict-doc" "plot-doc" "syntax-color-doc"))
(define scribblings '(("scribblings/rally-racket-draw.scrbl" (multi-page) ("GUI Libraries"))))
(define pkg-desc "Shows picts, plots and coloured #lang code in Rally")
(define pkg-authors '("marctjones"))
(define license 'MIT)
