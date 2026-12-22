#lang racket/base
;; A display list (gfx.rkt) drawn with Cairo, through a dc<%> of racket/draw's (layer 0): a frame's or a PDF's.
;;
;;   (paint-list! dc ops clip)   clip: the part of the surface that is painted, a rect in its units whatever the origin.
;;                               Text and groups are drawn past the dc and need it: a dc's own region cannot say it, as
;;                               the bounding box of an intersection is that of the union.
;;   (clear-area! dc r)          makes a rectangle transparent
;;
;; A smoothing mode holds to the end of the group it was set in. A surface has to start 'aligned: unsmoothed, as racket/draw
;; starts, a pen's edge that falls on a clip's edge can be drawn a pixel wider than without the clip, and Rally
;; repaints through clips.
(require racket/class racket/contract/base racket/draw racket/math racket/vector
         "../color.rkt" (only-in "../effect.rkt" filters-opacity) "../geom.rkt" "../paint.rkt" "bitmap.rkt" "objects.rkt" "shadow-tile.rkt" "text.rkt")
(provide (contract-out
          [paint-list! (-> (is-a?/c dc<%>) list? rect? void?)]
          [clear-area! (-> (is-a?/c dc<%>) rect? void?)]))

(define (paint-list! dc ops clip)
  (for ([op (in-list ops)])
    (define (at i) (vector-ref op i))
    (case (at 0)
      [(fill-rect)
       (define-values (x y w h) (box-at op 2))
       (fill-with! dc (at 1) x y w h)
       (send dc draw-rectangle x y w h)]
      [(fill-rounded-rect)
       (define-values (x y w h) (box-at op 2))
       (fill-with! dc (at 1) x y w h)
       (send dc draw-rounded-rectangle x y w h (at 6))]
      [(stroke-line)
       (send dc set-pen (ink (at 1)) (at 2) 'solid)
       (send dc draw-line (at 3) (at 4) (at 5) (at 6))]
      [(stroke-rect) (draw-outline! dc op 0)]
      [(stroke-rounded-rect) (draw-outline! dc op (at 7))]
      [(fill-path)
       (define object (path-object (at 2))) (define dx (at 3)) (define dy (at 4))
       (define-values (x y w h) (if (gradient? (at 1)) (send object get-bounding-box) (values 0 0 0 0)))
       (fill-with! dc (at 1) (+ x dx) (+ y dy) w h)
       (send dc draw-path object dx dy 'winding)]
      [(text) (draw-shaped! dc clip (at 1) (at 2) (at 3) (at 4) (at 5))]
      [(image) (draw-bitmap! dc (picture-object (at 1)) (at 2) (at 3) (at 4) (at 5))]
      [(image-scaled) (draw-bitmap! dc (picture-object (at 1)) (at 2) (at 3) #f (cons (at 4) (at 5)))]
      [(smoothing) (when (is-a? dc bitmap-dc%) (send dc set-smoothing (at 1)))]   ; paper has no pixels to be put on
      [(shadow) (for ([s (in-list (reverse (at 1)))]) (draw-shadow! dc s (at 2) (at 3) (at 4) (at 5) (at 6)))]
      ;; Cairo has no blur of its own, so glass is its tint
      [(glass)
       (define-values (x y w h) (box-at op 1))
       (fill-with! dc (at 8) x y w h)
       (send dc draw-rounded-rectangle x y w h (at 5))]
      [(clear) (define-values (x y w h) (box-at op 1)) (clear-area! dc (rect x y w h))]
      [(clip) (define-values (x y w h) (box-at op 1)) (paint-clipped! dc x y w h (at 5) clip)]
      [(translate)
       (define-values (ox oy) (send dc get-origin))
       (define smoothing (send dc get-smoothing))
       (send dc set-origin (+ ox (at 1)) (+ oy (at 2)))
       (paint-list! dc (at 3) clip)
       (send dc set-origin ox oy)
       (send dc set-smoothing smoothing)]
      [(opacity) (define-values (x y w h) (box-at op 2)) (paint-group! dc (at 1) x y w h (at 6) clip)]
      ;; a plain version of a layer: faded and moved, neither blurred nor coloured
      [(layer)
       (define-values (x y w h) (box-at op 5))
       (define alpha (filters-opacity (at 3)))
       (if (at 4) (paint-moved! dc alpha (at 4) x y w h (at 9)) (paint-group! dc alpha x y w h (at 9) clip))]
      [else (raise-argument-error 'paint-list! "a display-list operation" op)])))
;; the four fields of op from the i-th on, a box
(define (box-at op i) (values (vector-ref op i) (vector-ref op (+ i 1)) (vector-ref op (+ i 2)) (vector-ref op (+ i 3))))

;; ---- fills and outlines -----------------------------------------------------------------------

;; what a fill has for an outline, and an outline for a fill
(define no-pen (make-pen #:style 'transparent))
(define no-brush (make-brush #:style 'transparent))

;; A color as racket/draw takes it.
(define (ink color) (color-object (parse-color color)))
;; Sets dc to fill with a paint, over a shape that takes the box x y w h.
(define (fill-with! dc paint x y w h)
  (send dc set-pen no-pen)
  (if (gradient? paint)
      (send dc set-brush (new brush% [gradient (dc-gradient paint x y w h)]))
      (send dc set-brush (ink paint) 'solid)))
;; A gradient of racket/draw's, over the box.
(define (dc-gradient p x y w h)
  (define stops (for/list ([s (in-list (gradient-stops p))]) (list (car s) (ink (cdr s)))))
  (cond
    [(linear-gradient? p)
     (define from (linear-gradient-from p))
     (define-values (x0 dx) (case from [(left top-left bottom-left) (values x w)] [(right top-right bottom-right) (values (+ x w) (- w))] [else (values x 0)]))
     (define-values (y0 dy) (case from [(top top-left top-right) (values y h)] [(bottom bottom-left bottom-right) (values (+ y h) (- h))] [else (values y 0)]))
     (define across (sqrt (+ (* dx dx) (* dy dy))))
     (define part (if (and (linear-gradient-length p) (> across 0)) (/ (linear-gradient-length p) across) 1))
     (new linear-gradient% [x0 x0] [y0 y0] [x1 (+ x0 (* part dx))] [y1 (+ y0 (* part dy))] [stops stops])]
    [else
     (define cx (+ x (* w (car (radial-gradient-center p))))) (define cy (+ y (* h (cdr (radial-gradient-center p)))))
     (new radial-gradient% [x0 cx] [y0 cy] [r0 0] [x1 cx] [y1 cy] [r1 (* (max w h) (radial-gradient-radius p))] [stops stops])]))
;; An outline in a gradient, `width` wide and centered on the edge of the box: racket/draw's pens have none, so it is what
;; lies between two boxes, filled.
(define (fill-outline! dc paint width x y w h radius)
  (define half (/ width 2))
  (define path (new dc-path%))
  (define (box! by)
    (define bw (+ w (* 2 by))) (define bh (+ h (* 2 by)))
    (define r (min (max 0 (+ radius by)) (/ (max 0 bw) 2) (/ (max 0 bh) 2)))
    (when (and (> bw 0) (> bh 0))
      (if (and (> radius 0) (> r 0))
          (send path rounded-rectangle (- x by) (- y by) bw bh r)
          (send path rectangle (- x by) (- y by) bw bh))))
  (box! half) (box! (- half))
  (fill-with! dc paint (- x half) (- y half) (+ w width) (+ h width))
  (send dc draw-path path 0 0 'odd-even))

;; A rectangle's outline of `width`, centered on its edge (as a pen draws it); op: name, paint, width, and the box.
(define (draw-outline! dc op radius)
  (define paint (vector-ref op 1)) (define width (vector-ref op 2))
  (define-values (x y w h) (box-at op 3))
  (cond
    [(gradient? paint) (fill-outline! dc paint width x y w h radius)]
    [else
     (send dc set-pen (ink paint) width 'solid)
     (send dc set-brush no-brush)
     (if (eq? (vector-ref op 0) 'stroke-rect)
         (send dc draw-rectangle x y w h)
         (send dc draw-rounded-rectangle x y w h radius))]))

;; ---- images -----------------------------------------------------------------------------------

;; img, or a part of it, at x, y; scaled, smoothly, to a size when there is one.
(define (draw-bitmap! dc img x y part size)
  (define-values (sx sy sw sh)
    (if part
        (values (car part) (cadr part) (caddr part) (cadddr part))
        (values 0 0 (send img get-width) (send img get-height))))
  (void (cond
          [size (draw-stretched! dc img x y (car size) (cdr size) sx sy sw sh)]
          [part (send dc draw-bitmap-section img x y sx sy sw sh)]
          [else (send dc draw-bitmap img x y)])))

;; Part of an image at another size. racket/draw's draw-bitmap-section-smooth is this, for a bitmap's dc only and not a printer's.
(define (draw-stretched! dc img x y w h sx sy sw sh)
  (define was (send dc get-transformation)) (define smoothing (send dc get-smoothing))
  (define (ratio to from) (if (zero? from) 1.0 (/ to from)))
  (define across (ratio w sw)) (define down (ratio h sh))
  (unless (or (zero? across) (zero? down))
    (send dc scale across down)
    (when (eq? smoothing 'unsmoothed) (send dc set-smoothing 'aligned))
    (send dc draw-bitmap-section img (/ x across) (/ y down) sx sy sw sh)
    (when (eq? smoothing 'unsmoothed) (send dc set-smoothing 'unsmoothed))
    (send dc set-transformation was)))

;; ---- groups ----------------------------------------------------------------------------------

;; The box x y w h, in the units of the origin, that is inside clip, in the surface's.
(define (cut dc clip x y w h)
  (define-values (ox oy) (send dc get-origin))
  (rect-intersect clip (rect (+ x ox) (+ y oy) (max 0 w) (max 0 h))))

(define (paint-clipped! dc x y w h ops clip)
  (define inner (cut dc clip x y w h))
  (unless (rect-empty? inner)
    (define old (send dc get-clipping-region))
    (define smoothing (send dc get-smoothing))
    (define r (new region% [dc dc]))
    (send r set-rectangle x y w h)
    (when old (send r intersect old))
    (send dc set-clipping-region r)
    (paint-list! dc ops inner)
    (send dc set-clipping-region old)
    (send dc set-smoothing smoothing)))

(define (clear-area! dc r)
  (define old (send dc get-clipping-region))
  (send dc set-clipping-rect (rect-x r) (rect-y r) (rect-w r) (rect-h r))
  (send dc erase)
  (send dc set-clipping-region old))

;; A group as one picture laid on the surface at `alpha`. It is drawn on an image of its own, as large as what shows of the
;; box, which holds all of it. On paper, where there are no pixels to match, Cairo keeps the group as it is.
(define (paint-group! dc alpha x y w h ops clip)
  (define shown (cut dc clip x y w h))
  (define smoothing (send dc get-smoothing))
  (cond
    [(or (zero? alpha) (rect-empty? shown)) (void)]
    [(= alpha 1) (paint-list! dc ops clip)]
    [(is-a? dc bitmap-dc%)
     (define scale (backing-scale dc))
     (define-values (ox oy) (send dc get-origin))
     (define left (exact-floor (* (rect-x shown) scale))) (define top (exact-floor (* (rect-y shown) scale)))
     (define (pixels from to) (max 1 (- (exact-ceiling (* to scale)) from)))
     (define image (make-pixel-bitmap (pixels left (rect-right shown)) (pixels top (rect-bottom shown)) scale))
     (define group (new bitmap-dc% [bitmap image]))
     (send group set-smoothing smoothing)
     (define gx (/ left scale)) (define gy (/ top scale))     ; where the image is on the surface
     (send group set-origin (- ox gx) (- oy gy))
     (paint-list! group ops (rect-translate shown (- gx) (- gy)))
     (define was (send dc get-alpha))
     (send dc set-alpha (* was alpha))
     (send dc draw-bitmap image (- gx ox) (- gy oy))
     (send dc set-alpha was)]
    [else
     (send dc start-alpha alpha)
     (paint-list! dc ops clip)
     (send dc end-alpha)
     (send dc set-smoothing smoothing)]))
;; A group moved by a matrix: drawn upright on an image of its own, all of it, which is then laid through the matrix.
(define (paint-moved! dc alpha matrix x y w h ops)
  (unless (or (zero? alpha) (<= w 0) (<= h 0))
    (define scale (backing-scale dc))
    (define (pixels v) (max 1 (exact-ceiling (* v scale))))
    (define image (make-pixel-bitmap (pixels w) (pixels h) scale))
    (define group (new bitmap-dc% [bitmap image]))
    (send group set-smoothing (send dc get-smoothing))
    (send group set-origin (- x) (- y))
    (paint-list! group ops (rect 0 0 w h))
    (define was (send dc get-alpha)) (define placed (send dc get-transformation))
    (send dc set-alpha (* was alpha))
    (send dc transform (vector->immutable-vector (vector-map exact->inexact matrix)))
    (send dc draw-bitmap image x y)
    (send dc set-transformation placed)
    (send dc set-alpha was)))
(define (backing-scale dc)
  (if (is-a? dc bitmap-dc%) (send (send dc get-bitmap) get-backing-scale) (send dc get-backing-scale)))

;; ---- shadows ---------------------------------------------------------------------------------

;; A blurred box (shadow-tile.rkt) kept for its blur and its corners. What is between the corners is the same all along, so a
;; box of any size is drawn from one image in nine pieces, on whole device pixels.
(define (draw-shadow! dc s x y w h radius)
  (define scale (backing-scale dc))
  (define-values (ox oy) (send dc get-origin))
  (define spread (shadow-spread s))
  (define (pixels v) (exact-round (* v scale)))
  (define left (pixels (+ x ox (shadow-x s) (- spread)))) (define top (pixels (+ y oy (shadow-y s) (- spread))))
  (define wide (- (pixels (+ x ox (shadow-x s) w spread)) left)) (define high (- (pixels (+ y oy (shadow-y s) h spread)) top))
  (define color (shadow-color s))
  (when (and (> wide 0) (> high 0) (> w 0) (> h 0) (> (rgba-alpha color) 0))
    (define corner (min (if (> radius 0) (pixels (max 0 (+ radius spread))) 0) (quotient (min wide high) 2)))
    (define t (shadow-tile color (pixels (shadow-blur s)) corner wide high))
    (for* ([row (in-list (shadow-tile-rows t))] [column (in-list (shadow-tile-columns t))])
      (define-values (sx sw dx dw) (apply values column)) (define-values (sy sh dy dh) (apply values row))
      (draw-stretched! dc (shadow-tile-image t)
                       (- (/ (+ left dx) scale) ox) (- (/ (+ top dy) scale) oy) (/ dw scale) (/ dh scale) sx sy sw sh))))
