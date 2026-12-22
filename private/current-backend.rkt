#lang racket/base
;; The drawing backend in use (layer 0): Skia's (skia/). Without its library nothing can be drawn, so requiring this then raises,
;; with the reason.
;;
;;   current-drawing-backend         a parameter. What one backend shaped another cannot draw
;;   (add-font-file! path family)    as the backend's add-font!
(require racket/contract/base "drawing-backend.rkt" "../skia/backend.rkt")
(provide (contract-out
          [current-drawing-backend (parameter/c drawing-backend?)]
          [add-font-file! (-> path? string? boolean?)]))

(define current-drawing-backend
  (make-parameter
   (let ([skia (open-skia)])
     (if (string? skia) (error 'rally "cannot draw without Skia: ~a" skia) skia))))

(define (add-font-file! path family)
  ((drawing-backend-add-font! (current-drawing-backend)) path family))
