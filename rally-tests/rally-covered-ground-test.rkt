#lang racket/base
;; The ground is laid only where it can be seen (rally/private/drawing/covered-ground.rkt), and nobody can tell from the pixels.
(require rackunit racket/list (only-in ffi/unsafe ptr-ref _uint32)
         "../rally/private/base/geom.rkt" "../rally/private/drawing/gfx.rkt" (submod "../rally/private/drawing/gfx.rkt" recording) "../rally/private/drawing/color.rkt"
         "../rally/private/drawing/covered-ground.rkt" "../rally/private/drawing/current-backend.rkt" "../rally/private/drawing/drawing-backend.rkt")

(define (record draw) (let ([g (recording-gfx (measure-gfx))]) (draw g) (recorded g)))
(define area (rect 0 0 60 40))
(define all (list area))
(define (left draw) (ground-to-fill (record draw) area))

(test-case "nothing is left under what fills all, and the corners' bands under a rounded box"
  (check-equal? (left (lambda (g) (fill-rect! g "white" 0 0 60 40))) '())
  (check-equal? (left (lambda (g) (call-with-translation g 0 0 (lambda () (call-with-clip g -5 -5 90 90 (lambda () (fill-rect! g "white" -1 0 80 80))))))) '())
  (check-equal? (left (lambda (g) (fill-rounded-rect! g "white" 0 0 60 40 6))) (list (rect 0 0 60 7) (rect 0 33 60 7))))

(test-case "all of it is laid under what can be seen through, is small, or comes after something else"
  (check-equal? (left void) all)
  (check-equal? (left (lambda (g) (fill-rect! g (rgba 255 255 255 0.9) 0 0 60 40))) all)
  (check-equal? (left (lambda (g) (fill-rect! g "white" 0 0 20 20))) all)
  (check-equal? (left (lambda (g) (call-with-opacity g 0.5 0 0 60 40 (lambda () (fill-rect! g "white" 0 0 60 40))))) all)
  (check-equal? (left (lambda (g) (draw-glass! g 0 0 60 40 0 4 1 "white") (fill-rect! g "white" 0 0 60 40))) all)
  (check-equal? (left (lambda (g) (for ([i 100]) (fill-rect! g "white" i 0 1 1)) (fill-rect! g "white" 0 0 60 40))) all))

;; What is on a frame that held something else, after ground on each of rects and then ops.
(define (pixels ops rects scale)
  (define backend (current-drawing-backend))
  (define f ((drawing-backend-make-frame backend) (ceiling (* scale 60)) (ceiling (* scale 40)) scale #f '()))
  (define (paint! ops) ((drawing-backend-paint backend) f ops '()))
  (paint! (record (lambda (g) (fill-rect! g "magenta" 0 0 60 40))))
  (paint! (append (record (lambda (g) (for ([r (in-list rects)]) (fill-rect! g "#E0F0D0" (rect-x r) (rect-y r) (rect-w r) (rect-h r))))) ops))
  (for/list ([i (in-range (* (frame-wide f) (frame-high f)))]) (ptr-ref (frame-pointer f) _uint32 i)))

(test-case "random drawings look the same as on a ground that is laid whole"
  (define seen 0)     ; how many left some of the ground out
  (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
    (for ([seed (in-range 240)])
      (random-seed seed)
      (define (near v) (+ v (list-ref '(0 0 0 1/3 1/2 -2/3 0.3 3 -4) (random 9))))
      (define (some g depth)
        (define-values (x y w h) (values (near 0) (near 0) (near 60) (near 40)))
        (define ink (list-ref (list "white" "#AABBCC" (rgba 0 0 255 0.4)) (random 3)))
        (case (random (if (zero? depth) 4 6))
          [(0) (gfx-set-smoothing! g (if (zero? (random 2)) 'aligned 'smoothed)) (fill-rect! g ink x y w h)]
          [(1) (fill-rect! g ink x y w h)]
          [(2) (fill-rounded-rect! g ink x y w h (random 9))]
          [(3) (fill-rect! g ink (random 50) (random 30) 7 5)]
          [(4) (call-with-clip g x y w h (lambda () (some g (sub1 depth)) (some g (sub1 depth))))]
          [(5) (call-with-translation g (near 0) (near 0) (lambda () (some g (sub1 depth))))]))
      (define scale (list-ref '(1 5/4 7/4 2) (modulo seed 4)))
      (define ops (record (lambda (g) (for ([_ 3]) (some g 2)))))
      (define rects (ground-to-fill ops area))
      (unless (equal? rects all) (set! seen (add1 seen)))
      (check-equal? (pixels ops rects scale) (pixels ops all scale) (format "seed ~a: ~s" seed ops))))
  (check-true (> seen 60) (format "only ~a drawings covered the ground" seen)))
