#lang racket/base
;; With Skia in use, nothing of Rally's loads racket/draw, nor with it Cairo and Pango (rally #364). Where Skia's library is not
;; installed Cairo is in use, and there is nothing to ask.
(require rackunit "../main.rkt" "../private/current-backend.rkt" "../private/drawing-backend.rkt")

(when (eq? (drawing-backend-name (current-drawing-backend)) 'skia)
  (test-case "Rally with Skia does not load racket/draw"
    (check-false (module-declared? 'racket/draw #f))))
