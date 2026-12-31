#lang racket/base
;; What paths make together and say of themselves (layer 0; docs/DESIGN.md §6 "Drawing values"). path.rkt has the value, and is pure; this
;; asks the drawing backend.
;;
;;   (path-union p q ...)  (path-intersect p q ...)  (path-subtract p q ...)   what is in any, in all, or in the first alone, as a path
;;   (path-contains? p x y)       whether a place is inside, by the path's own rule; each part counts as closed
;;   (path-length p)              how long the outline is, all its parts one after the other
;;   (path-point p distance)      -> x, y and the way it goes there, in degrees as call-with-transform turns: 0 to the right, 90 down.
;;                                Before the start it is the start, and past the end the end
(require racket/math "../base/contract.rkt" "path.rkt" "current-backend.rkt" "drawing-backend.rkt")
(define join/c (->* (drawing-path?) #:rest (listof drawing-path?) drawing-path?))
(provide
 (contract-out
  [path-union join/c]
  [path-intersect join/c]
  [path-subtract join/c]
  [path-contains? (-> drawing-path? rational? rational? boolean?)]
  [path-length (-> drawing-path? (>=/c 0))]
  [path-point (-> drawing-path? rational? (values rational? rational? rational?))]))

(define ((joining how) p . more)
  (define join (drawing-backend-join-paths (current-drawing-backend)))
  (for/fold ([p p]) ([q (in-list more)]) (join p q how)))
(define path-union (procedure-rename (joining 'union) 'path-union))
(define path-intersect (procedure-rename (joining 'intersect) 'path-intersect))
(define path-subtract (procedure-rename (joining 'subtract) 'path-subtract))

(define (path-contains? p x y) ((drawing-backend-in-path? (current-drawing-backend)) p x y))
(define (path-length p)
  (define-values (long x y dx dy) ((drawing-backend-along-path (current-drawing-backend)) p 0))
  long)
(define (path-point p distance)
  (define-values (long x y dx dy) ((drawing-backend-along-path (current-drawing-backend)) p distance))
  (values x y (if (and (zero? dx) (zero? dy)) 0.0 (radians->degrees (atan dy dx)))))
