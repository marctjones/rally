#lang racket/base
;; What the tests read pixels with. An image is a canvas (below), a picture, or a frame of the drawing backend's.
;;
;;   (get-argb-pixels image x y w h bytes #:unscaled? #f)   fills bytes with alpha, red, green and blue, colours not multiplied by
;;                                                          the alpha. The places are in units, one pixel read for each, or
;;                                                          with #:unscaled? the image's own pixels
;;   (image-width i) (image-height i) (image-scale i)       the first two in units
;;   (make-image w h #:scale 1 #:opaque? #f)                a canvas, clear, or white when opaque?
;;   (image-picture i)                                    it as a picture
;;   (image-gfx canvas)                                     the surface that draws on it. What is drawn is on it once it is read
(require "../rally/private/drawing/gfx.rkt" (submod "../rally/private/drawing/gfx.rkt" recording) "../rally/private/drawing/picture.rkt" "../rally/private/drawing/current-backend.rkt" "../rally/private/drawing/drawing-backend.rkt")
(provide get-argb-pixels image-width image-height image-scale make-image image-gfx image-frame image-picture)

;; painted: how many of the surface's operations are on the frame
(struct canvas (frame gfx [painted #:mutable]))
(define (make-image w h #:scale [scale 1] #:opaque? [opaque? #f])
  (define (pixels v) (inexact->exact (ceiling (* scale v))))
  (canvas ((drawing-backend-make-frame (current-drawing-backend)) (pixels w) (pixels h) scale (not opaque?) '()) (make-gfx w h scale) 0))
(define (image-gfx c) (canvas-gfx c))
(define (image-frame c)
  (define f (canvas-frame c)) (define ops (recorded (canvas-gfx c)))
  ((drawing-backend-paint (frame-backend f)) f (list-tail ops (canvas-painted c)) '())
  (set-canvas-painted! c (length ops))
  f)
(define (image-picture i)
  (cond [(picture? i) i]
        [else (define f (if (canvas? i) (image-frame i) i)) ((drawing-backend-read-frame (frame-backend f)) f)]))

(define (image-scale i) (cond [(picture? i) (picture-scale i)] [else (frame-scale (if (canvas? i) (canvas-frame i) i))]))
(define (size i) (if (picture? i) (picture-size i) (let ([f (if (canvas? i) (canvas-frame i) i)]) (values (/ (frame-wide f) (frame-scale f)) (/ (frame-high f) (frame-scale f))))))
;; a frame has the whole pixels that cover its size
(define (whole v) (inexact->exact (floor v)))
(define (image-width i) (let-values ([(w h) (size i)]) (whole w)))
(define (image-height i) (let-values ([(w h) (size i)]) (whole h)))

(define pixels-of (let ([kept (make-weak-hasheq)])   ; a picture does not change
  (lambda (p) (hash-ref! kept p (lambda () (call-with-values (lambda () (picture-pixels p)) list))))))
(define (get-argb-pixels i x y w h bs #:unscaled? [unscaled? #f])
  (define p (image-picture i))
  (define step (if unscaled? 1 (picture-scale p)))
  (define all (pixels-of p)) (define wide (car all)) (define high (cadr all)) (define rgba (caddr all))
  (for* ([row (in-range h)] [column (in-range w)])
    (define px (inexact->exact (floor (* step (+ x column))))) (define py (inexact->exact (floor (* step (+ y row)))))
    (when (and (< -1 px wide) (< -1 py high))
      (define from (* 4 (+ px (* py wide)))) (define to (* 4 (+ column (* row w))))
      (bytes-set! bs to (bytes-ref rgba (+ from 3)))
      (bytes-copy! bs (+ to 1) rgba from (+ from 3)))))
