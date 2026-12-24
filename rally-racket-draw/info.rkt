#lang info
;; rally-racket-draw (#353): what Racket's own libraries make, shown in Rally: picts, plots and coloured #lang code. It may
;; use racket/draw, which Rally's public names do not. An install does not compile it, so that the package does not depend on
;; the libraries it needs: draw-lib, pict-lib, plot-lib and syntax-color-lib, which a full Racket has. Racket compiles it where it is used.
(define compile-omit-paths 'all)
