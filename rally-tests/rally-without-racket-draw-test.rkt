#lang racket/base
;; Nothing of Rally's loads racket/draw, nor with it Cairo and Pango (rally #364, #386).
(require rackunit "../rally/main.rkt")

(test-case "Rally does not load racket/draw"
  (check-false (module-declared? 'racket/draw #f)))
