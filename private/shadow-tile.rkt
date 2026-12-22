#lang racket/base
;; Blurred boxes for shadows (layer 0; docs/DESIGN.md §6 "Paints, shadows and opacity"). All measures are device pixels.
;;
;;   (shadow-tile color blur corner w h)   the shadow of a w x h box whose corners have this radius, in color,
;;       for gfx.rkt's draw-shadow!
;;   shadow-tile-image                     its image: a larger box has a smaller one, whose middle row and column are drawn wider
;;   shadow-tile-columns, shadow-tile-rows  the pieces to draw, along x and along y: each a list of where it starts in the image
;;       and how long it is there, then where it goes, from the box's own left or top, and how long it is made
;;
;; The blur is three box blurs, whose sum is a Gaussian's shape to within a few percent and costs the same at any size. An
;; image depends on the box's size only where the box is smaller than its two blurred corners, so a menu that grows a row has
;; the image it had. They are kept, by what they are made from.
(require racket/class racket/draw racket/flonum racket/math racket/contract/base)
(define px/c exact-nonnegative-integer?)
(provide
 (contract-out
  [shadow-tile (-> (is-a?/c color%) px/c px/c exact-positive-integer? exact-positive-integer? tile?)]
  [rename tile-image shadow-tile-image (-> tile? (is-a?/c bitmap%))]
  [rename tile-columns shadow-tile-columns (-> tile? (listof (list/c px/c px/c exact-integer? px/c)))]
  [rename tile-rows shadow-tile-rows (-> tile? (listof (list/c px/c px/c exact-integer? px/c)))]
  [shadow-tiles-made (-> px/c)]))

(struct tile (image columns rows))

;; Half of a box blur's width less one: three of them have a Gaussian's deviation of blur/2.
(define (half-box blur) (max 0 (exact-round (/ (- (* 0.94 blur) 1) 2))))


;; Pixels between the corners of an image that is drawn wider: the one to draw wide, and its two neighbours, which smoothing reads.
(define plain 3)

(define (shadow-tile color blur corner w h)
  (define half (if (zero? blur) 0 (half-box blur)))
  (define out (* 3 half))               ; how far the blur reaches, outside the box and inside
  (define edge (+ out corner))          ; from the box's side to where nothing changes any more
  (define (fit n) (min n (+ edge edge plain)))
  (define (pieces n)
    (cond
      [(= (fit n) n) (list (list 0 (+ n (* 2 out)) (- out) (+ n (* 2 out))))]
      [else
       (define end (+ out edge))
       (list (list 0 end (- out) end)
             (list (+ end 1) 1 edge (- n (* 2 edge)))
             (list (+ end plain) end (- n edge) end))]))
  (define shape (list half corner (fit w) (fit h)))
  (define ink (list (send color red) (send color green) (send color blue) (send color alpha)))
  (define image
    (kept images (cons ink shape)
          (lambda () (inked color (kept covers shape (lambda () (apply blurred-box shape))) (+ (fit w) (* 2 out))))))
  (tile image (pieces w) (pieces h)))

;; What was made, by what it was made from: when the young ones are many they become the old, and those not asked for since
;; the last turn go. A shape is kept apart from its image, so a shadow that fades is blurred once.
(struct store (limit [young #:mutable] [old #:mutable]))
(define (make-store limit) (store limit (make-hash) (make-hash)))
(define images (make-store 48))
(define covers (make-store 12))
(define made 0)
(define (shadow-tiles-made) made)       ; the shapes blurred so far, for a test or a benchmark to count
(define (kept s key make)
  (or (hash-ref (store-young s) key #f)
      (let ([v (or (hash-ref (store-old s) key #f) (make))])
        (when (>= (hash-count (store-young s)) (store-limit s))
          (set-store-old! s (store-young s))
          (set-store-young! s (make-hash)))
        (hash-set! (store-young s) key v)
        v)))

;; The image, `wide` across, of a color as strong at each pixel as the cover there. The color's alpha is in it: racket/draw
;; draws the whole of a bitmap, not the section asked for, when the surface's own alpha is below 1.
(define (inked color cover wide)
  (define size (bytes-length cover))
  (define argb (make-bytes (* 4 size)))
  (define alpha (send color alpha))
  (define r (send color red)) (define g (send color green)) (define b (send color blue))
  (define strengths (apply bytes (for/list ([v (in-range 256)]) (exact-round (* alpha v)))))
  (for ([v (in-bytes cover)] [i (in-range 0 (* 4 size) 4)])
    (bytes-set! argb i (bytes-ref strengths v))
    (bytes-set! argb (+ i 1) r) (bytes-set! argb (+ i 2) g) (bytes-set! argb (+ i 3) b))
  (define high (quotient size wide))
  (define image (make-bitmap wide high))
  (send image set-argb-pixels 0 0 wide high argb)
  image)

;; How much of each pixel the blurred box covers, a byte each, row by row. Blurring along x and then along y is blurring both,
;; so along x only the rows through a corner and one other are blurred, and along y only the left half's columns.
(define (blurred-box half corner w h)
  (set! made (add1 made))
  (define out (* 3 half))
  (define wide (+ w (* 2 out))) (define high (+ h (* 2 out)))
  (define rows
    (for/vector ([y (in-range (min (+ corner 1) (quotient (+ h 1) 2)))])
      (define row (make-flvector wide))
      (for ([x (in-range w)]) (flvector-set! row (+ out x) (corner-cover corner (min x (- w x 1)) y)))
      (blurred row half)))
  (define last-row (- (vector-length rows) 1))
  (define cover (make-bytes (* wide high)))
  (for ([x (in-range (quotient (+ wide 1) 2))])
    (define column (make-flvector high))
    (for ([y (in-range h)])
      (flvector-set! column (+ out y) (flvector-ref (vector-ref rows (min y (- h y 1) last-row)) x)))
    (for ([v (in-flvector (blurred column half))] [y (in-naturals)])
      (define byte (max 0 (min 255 (fl->exact-integer (flround (fl* 255.0 v))))))
      (bytes-set! cover (+ x (* wide y)) byte)
      (bytes-set! cover (+ (- wide x 1) (* wide y)) byte)))
  cover)

;; How much of the pixel this far from the box's nearest two sides is in the box, 0 to 1.
(define (corner-cover corner x y)
  (define r (->fl corner))
  (define dx (- r (+ 0.5 (->fl x)))) (define dy (- r (+ 0.5 (->fl y))))
  (if (and (> dx 0.0) (> dy 0.0)) (max 0.0 (min 1.0 (+ 0.5 (- r (flsqrt (+ (* dx dx) (* dy dy))))))) 1.0))

;; The line blurred three times, each value becoming the mean of itself and `half` on each side. Past the ends is nothing.
(define (blurred line half)
  (if (zero? half) line (for/fold ([line line]) ([_ (in-range 3)]) (box-blur line half))))
(define (box-blur line half)
  (define n (flvector-length line))
  (define result (make-flvector n))
  (define share (/ 1.0 (->fl (+ 1 (* 2 half)))))
  (for/fold ([sum (for/fold ([s 0.0]) ([i (in-range (min half n))]) (fl+ s (flvector-ref line i)))]) ([i (in-range n)])
    (define in (+ i half)) (define gone (- i half 1))
    (define now (fl- (if (< in n) (fl+ sum (flvector-ref line in)) sum) (if (>= gone 0) (flvector-ref line gone) 0.0)))
    (flvector-set! result i (fl* share now))
    now)
  result)
