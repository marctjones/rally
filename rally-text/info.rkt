#lang info
;; rally-text (#122): the text model Rally's fields and text view edit, and Rackmac's documents. racket/base only.
;; Until the repository splits into packages (#1), Rally and Rackmac load it by path inside this repository, as part of
;; the rally package, so a process has one copy of its structs.
(define collection "rally-text")
(define version "0.7.1")   ; beta, as Rally is
(define deps '("base"))
(define build-deps '("rackunit-lib" "scribble-lib" "racket-doc"))
(define scribblings '(("scribblings/rally-text.scrbl" (multi-page) ("Data Structures"))))
;; The benchmarks are run by hand (`racket rally-text/bench/bench.rkt`), never built or tested with the package.
(define compile-omit-paths '("bench"))
(define test-omit-paths '("bench"))
(define pkg-desc "A text model for editors: a chunk tree, change sets, markers, decorations, an undo tree and editor states, with no GUI")
(define pkg-authors '("marctjones"))
(define license 'MIT)
