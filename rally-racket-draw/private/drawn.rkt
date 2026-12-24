#lang racket/base
;; The one way from racket/draw to Rally: what a procedure draws on a dc<%>, as a picture.
(require racket/class racket/contract/base racket/draw "../../rally/draw.rkt")
(provide
 (contract-out
  [drawn-picture (-> (and/c rational? (>=/c 0)) (and/c rational? (>=/c 0)) (and/c rational? (>/c 0)) color/c (-> (is-a?/c dc<%>) any) picture?)]
  [draw-on-pixels! (-> gfx? picture? real? real? void?)]))

;; What draw draws in w x h units, with `scale` pixels to a unit, on a clear ground. ink: the colour of the pen and of text
;; until draw sets others.
(define (drawn-picture w h scale ink draw)
  (define (pixels v) (max 1 (inexact->exact (ceiling (* scale v)))))
  (define wide (pixels w)) (define high (pixels h))
  (define bitmap (make-bitmap wide high))
  (define dc (new bitmap-dc% [bitmap bitmap]))
  (define c (parse-color ink))
  (define color (make-color (rgba-red c) (rgba-green c) (rgba-blue c) (rgba-alpha c)))
  (send dc set-smoothing 'smoothed)
  (send dc set-scale scale scale)
  (send dc set-text-foreground color)
  (send dc set-pen color 1 'solid)
  (draw dc)
  (define pixels-of (make-bytes (* 4 wide high)))
  (send bitmap get-argb-pixels 0 0 wide high pixels-of)
  (alpha-last! pixels-of)
  (pixels->picture wide high pixels-of #:scale scale))

;; alpha, red, green, blue -> red, green, blue, alpha
(define (alpha-last! bs)
  (for ([i (in-range 0 (bytes-length bs) 4)])
    (define a (bytes-ref bs i))
    (bytes-copy! bs i bs (+ i 1) (+ i 4))
    (bytes-set! bs (+ i 3) a)))

;; Draws p with its top left at x, y, or up to a pixel nearer the origin, so that its pixels fall on the surface's own.
(define (draw-on-pixels! g p x y)
  (define scale (gfx-backing-scale g))
  (define (on-pixel v) (/ (floor (* v scale)) scale))
  (draw-image! g p (on-pixel x) (on-pixel y)))
