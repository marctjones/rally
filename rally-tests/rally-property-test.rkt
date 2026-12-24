#lang racket/base
;; Property-based tests (rackcheck, a test-only dependency): layout invariants of row and column,
;; and popup placement. Each property runs on generated sizes; a failure shrinks to a small case.
(require rackunit rackcheck racket/list
         "../rally/private/base/geom.rkt" (only-in "../rally/private/tree/element-author.rkt" element-bounds) "../rally/private/mechanisms/layout.rkt" "../rally/private/elements/image.rkt")

(define (lay el w h) (layout-child! el (tight w h)) (place-child! el 0 0) el)
(define (box w h #:grow [grow 0]) (canvas #f #:width w #:height h #:grow grow))

;; Up to six children, each 1-60 wide and 1-30 tall; a gap and padding of 0-12.
(define gen:sizes (gen:list (gen:tuple (gen:integer-in 1 60) (gen:integer-in 1 30)) #:max-length 6))
(define gen:spacing (gen:integer-in 0 12))

;; Along the axis: children in order, none overlapping, all inside the padding.
(define (check-flow! kids start-of extent-of lo hi)
  (for ([k (in-list kids)])
    (define b (element-bounds k))
    (check-true (>= (start-of b) lo) "a child starts inside the padding")
    (check-true (<= (+ (start-of b) (extent-of b)) hi) "a child ends inside the padding"))
  (for ([a (in-list kids)] [b (in-list (if (null? kids) '() (cdr kids)))])
    (check-true (<= (+ (start-of (element-bounds a)) (extent-of (element-bounds a)))
                    (start-of (element-bounds b)))
                "children are in order and do not overlap")))

(test-case "row: natural sizes in order, no overlap, inside the padding"
  (check-property
   (property ([sizes gen:sizes] [gap gen:spacing] [pad gen:spacing])
     (define kids (for/list ([s (in-list sizes)]) (box (first s) (second s))))
     (define need (+ (* 2 pad) (for/sum ([s (in-list sizes)]) (first s)) (* gap (max 0 (sub1 (length sizes))))))
     (define r (lay (apply row #:gap gap #:padding pad kids) (+ need 20) 100))
     (check-flow! kids rect-x rect-w pad (+ need 20 (- pad)))
     (for ([k (in-list kids)] [s (in-list sizes)])
       (check-equal? (rect-w (element-bounds k)) (first s) "a child without grow keeps its width")))))

(test-case "row: growing children share the room left over, filling the row exactly"
  (check-property
   (property ([sizes gen:sizes] [gap gen:spacing] [pad gen:spacing] [extra (gen:integer-in 0 200)])
     (unless (null? sizes)
       (define kids (for/list ([s (in-list sizes)]) (box (first s) (second s) #:grow 1)))
       (define need (+ (* 2 pad) (for/sum ([s (in-list sizes)]) (first s)) (* gap (sub1 (length sizes)))))
       (define w (+ need extra))
       (lay (apply row #:gap gap #:padding pad kids) w 100)
       (check-flow! kids rect-x rect-w pad (- w pad))
       (define used (+ (* 2 pad) (* gap (sub1 (length kids)))
                       (for/sum ([k (in-list kids)]) (rect-w (element-bounds k)))))
       (check-true (<= (abs (- used w)) 1) "the children and gaps fill the row")))))

(test-case "column: natural sizes in order, no overlap, inside the padding"
  (check-property
   (property ([sizes gen:sizes] [gap gen:spacing] [pad gen:spacing])
     (define kids (for/list ([s (in-list sizes)]) (box (first s) (second s))))
     (define need (+ (* 2 pad) (for/sum ([s (in-list sizes)]) (second s)) (* gap (max 0 (sub1 (length sizes))))))
     (lay (apply column #:gap gap #:padding pad kids) 100 (+ need 20))
     (check-flow! kids rect-y rect-h pad (+ need 20 (- pad))))))

;; ---- popups ---------------------------------------------------------------------------------------

(define gen:window (gen:tuple (gen:integer-in 100 800) (gen:integer-in 100 600)))

(test-case "popup placement: a popup that fits the window is placed wholly inside it"
  (check-property
   (property ([win-size gen:window]
              [fx (gen:integer-in 0 1000)] [fy (gen:integer-in 0 1000)]
              [aw (gen:integer-in 1 80)] [ah (gen:integer-in 1 40)]
              [fw (gen:integer-in 1 1000)] [fh (gen:integer-in 1 1000)]
              [placement (gen:one-of '(below right pointer))]
              [direction (gen:one-of '(ltr rtl))])
     (define-values (ww wh) (values (first win-size) (second win-size)))
     (define win (rect 0 0 ww wh))
     ;; an anchor inside the window, and a popup no larger than it
     (define anchor (rect (* (/ fx 1000) (max 0 (- ww aw))) (* (/ fy 1000) (max 0 (- wh ah)))
                          (min aw ww) (min ah wh)))
     (define w (max 1 (* (/ fw 1000) ww))) (define h (max 1 (* (/ fh 1000) wh)))
     (define-values (x y) (popup-position anchor w h win #:placement placement #:direction direction))
     (check-true (and (>= x 0) (>= y 0) (<= (+ x w) ww) (<= (+ y h) wh))
                 (format "~a×~a at ~a,~a in ~a×~a" w h x y ww wh)))))

(test-case "popup placement: below, it does not cover its anchor when there is room"
  (check-property
   (property ([fy (gen:integer-in 0 1000)] [h (gen:integer-in 1 200)])
     (define win (rect 0 0 400 600))
     (define anchor (rect 20 (* (/ fy 1000) 576) 100 24))
     (define-values (x y) (popup-position anchor 120 h win))
     (when (or (<= (+ (rect-bottom anchor) h) 600) (<= h (rect-y anchor)))
       (check-true (or (>= y (rect-bottom anchor)) (<= (+ y h) (rect-y anchor)))
                   "it sits below the anchor, or above it when below lacks room")))))
