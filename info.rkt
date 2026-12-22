#lang info
;; Rally (owner's name, 2026-12-20): a widget toolkit for Racket, drawn through racket/draw. It requires nothing of
;; Rackmac; Rackmac depends on it.
(define collection "rally")
;; Beta until the owner says that it is 1.0 (2026-12-22)
(define version "0.6")
;; Racket 9: task-view's work runs on a parallel thread (thread's #:pool)
(define deps '(("base" #:version "9.0") "draw-lib"
               "rackunit-lib"))   ; rally/test, the kit for an application's tests
(define build-deps '("compiler-lib" "rackcheck-lib" "scribble-lib" "racket-doc" "draw-doc"
                     "rackunit-doc"))   ; the tutorial's tests link to rackunit's checks
(define scribblings '(("scribblings/rally.scrbl" (multi-page) ("GUI Libraries"))))
(define pkg-desc "A GUI toolkit with its own windows on macOS, GTK 4 and Windows, drawn by Rally itself")
(define pkg-authors '("marctjones"))
(define license 'MIT)
;; rally-platform/ is a package of its own (rally #46), installed beside this one; until the split into
;; packages (#1) this repository's root is also the rally package, so it leaves that folder alone. rally-racket-draw/ (#353)
;; is left out because it needs pict-lib, plot-lib and syntax-color-lib, which rally does not.
(define compile-omit-paths '("rally-platform" "rally-racket-draw"))
(define test-omit-paths '("rally-platform" "rally-racket-draw"))
