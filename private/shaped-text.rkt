#lang racket/base
;; Text a font engine has shaped, as a display list holds it (layer 0; docs/DESIGN.md §6 "Text layout"): an immutable
;; value that says what it was made from and carries the engine's own handle, which `draw` draws (text-layout.rkt's
;; text-shaper says how it is called).
;;
;; Two are equal when they were made from equal runs, width, direction and indent by one engine, so two display lists are
;; compared without a look at the handle. A run whose ink is #f takes the ink of the drawing: one shaped text serves a
;; label in every colour.
(require racket/contract/base)
(provide (contract-out
          [struct shaped-text ([runs list?] [width (or/c #f real?)] [direction symbol?] [indent real?] [draw procedure?] [handle any/c])]
          [shaped-text-source (-> shaped-text? list?)]))

(struct shaped-text (runs width direction indent draw handle)
  #:property prop:equal+hash
  (list (lambda (a b same?)
          (and (eq? (shaped-text-draw a) (shaped-text-draw b)) (same? (shaped-text-source a) (shaped-text-source b))))
        (lambda (t hash-of) (hash-of (shaped-text-source t)))
        (lambda (t hash-of) (hash-of (shaped-text-source t)))))
;; What it was made from.
(define (shaped-text-source t)
  (list (shaped-text-runs t) (shaped-text-width t) (shaped-text-direction t) (shaped-text-indent t)))
