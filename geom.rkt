#lang racket/base
;; Geometry for the element tree (layer 0): sizes, rectangles, box constraints, and the rounding
;; that keeps neighbours from gapping or overlapping at fractional scales. Pure, racket/base only.
;;
;;   (size w h)  (rect x y w h)                        immutable
;;   (bc min-w max-w min-h max-h)                      box constraints; a max may be +inf.0
;;   tight  loose  unbounded  bc-constrain  bc-deflate  bc-with-max  bc-tight?
;;   rect-contains?  rect-intersect  rect-union  rect-translate  rect-empty?
;;   merge-damage                                       at most `max-damage` rectangles, touching ones joined
;;   round-edge  place-rect                             edges, not sizes, rounded to device pixels
;;   (popup-position anchor w h win #:placement p #:direction d)  -> (values x y): where a popup of
;;       w x h goes beside the anchor rectangle, inside the window rectangle win. p: 'below (a
;;       menu under its button), 'right (a submenu beside its item), 'pointer (a context menu or
;;       a tooltip at a point: the anchor is that point, 0 x 0). It flips to the other side when
;;       its own side lacks room and the other has more, then shifts to stay inside. Right to left,
;;       'below aligns end edges and 'right opens to the left.
(require racket/list racket/math)
(provide (struct-out size) (struct-out rect) (struct-out bc)
         tight loose unbounded bc-constrain bc-deflate bc-with-max bc-tight? bc-bounded-w? bc-bounded-h?
         rect-contains? rect-intersect rect-union rect-translate rect-empty? rect-right rect-bottom
         merge-damage max-damage round-edge place-rect popup-position)

(struct size (w h) #:transparent)
(struct rect (x y w h) #:transparent)
(struct bc (min-w max-w min-h max-h) #:transparent)

(define (tight w h) (bc w w h h))
(define (loose w h) (bc 0 w 0 h))
(define unbounded (bc 0 +inf.0 0 +inf.0))
(define (bc-tight? c) (and (= (bc-min-w c) (bc-max-w c)) (= (bc-min-h c) (bc-max-h c))))
(define (bc-bounded-w? c) (< (bc-max-w c) +inf.0))
(define (bc-bounded-h? c) (< (bc-max-h c) +inf.0))

;; s pulled inside c.
(define (bc-constrain c s)
  (size (max (bc-min-w c) (min (bc-max-w c) (size-w s)))
        (max (bc-min-h c) (min (bc-max-h c) (size-h s)))))

;; c with dw, dh taken off every bound (padding, a border), never below 0.
(define (bc-deflate c dw dh)
  (define (d v by) (if (= v +inf.0) v (max 0 (- v by))))
  (bc (d (bc-min-w c) dw) (d (bc-max-w c) dw) (d (bc-min-h c) dh) (d (bc-max-h c) dh)))

;; c with its maxima replaced (#f keeps one), minima pulled down to fit.
(define (bc-with-max c #:w [w #f] #:h [h #f])
  (define mw (or w (bc-max-w c))) (define mh (or h (bc-max-h c)))
  (bc (min (bc-min-w c) mw) mw (min (bc-min-h c) mh) mh))

(define (rect-right r) (+ (rect-x r) (rect-w r)))
(define (rect-bottom r) (+ (rect-y r) (rect-h r)))
(define (rect-empty? r) (or (<= (rect-w r) 0) (<= (rect-h r) 0)))
(define (rect-contains? r x y)
  (and (<= (rect-x r) x) (< x (rect-right r)) (<= (rect-y r) y) (< y (rect-bottom r))))
(define (rect-translate r dx dy) (rect (+ (rect-x r) dx) (+ (rect-y r) dy) (rect-w r) (rect-h r)))
(define (rect-intersect a b)
  (define x0 (max (rect-x a) (rect-x b))) (define y0 (max (rect-y a) (rect-y b)))
  (define x1 (min (rect-right a) (rect-right b))) (define y1 (min (rect-bottom a) (rect-bottom b)))
  (rect x0 y0 (max 0 (- x1 x0)) (max 0 (- y1 y0))))
(define (rect-union a b)
  (define x0 (min (rect-x a) (rect-x b))) (define y0 (min (rect-y a) (rect-y b)))
  (rect x0 y0 (- (max (rect-right a) (rect-right b)) x0) (- (max (rect-bottom a) (rect-bottom b)) y0)))

;; Damage as at most max-damage rectangles: empty ones dropped, any that touch or overlap joined,
;; then, while there are too many, the pair whose union adds the least area joined.
(define max-damage 6)
(define (touch? a b)
  (and (<= (rect-x a) (rect-right b)) (<= (rect-x b) (rect-right a))
       (<= (rect-y a) (rect-bottom b)) (<= (rect-y b) (rect-bottom a))))
(define (area r) (* (rect-w r) (rect-h r)))
(define (merge-damage rs)
  (define joined
    (for/fold ([acc '()]) ([r (in-list rs)] #:unless (rect-empty? r))
      (let loop ([r r] [acc acc])
        (define hit (findf (lambda (q) (touch? q r)) acc))
        (if hit (loop (rect-union hit r) (remq hit acc)) (cons r acc)))))
  (let shrink ([acc joined])
    (if (<= (length acc) max-damage)
        (reverse acc)
        (let ()
          (define best
            (for*/fold ([best #f]) ([a (in-list acc)] [b (in-list acc)] #:unless (eq? a b))
              (define cost (- (area (rect-union a b)) (area a) (area b)))
              (if (or (not best) (< cost (car best))) (list cost a b) best)))
          (shrink (cons (rect-union (cadr best) (caddr best)) (remq (cadr best) (remq (caddr best) acc))))))))

;; v rounded to the nearest device pixel at `scale`, in logical units.
(define (round-edge v scale) (/ (exact-round (* v scale)) scale))
;; The rectangle at (x, y) of w by h with each edge rounded, so that two neighbours sharing an edge
;; share it exactly at any scale.
(define (place-rect x y w h scale)
  (define x0 (round-edge x scale)) (define y0 (round-edge y scale))
  (rect x0 y0 (- (round-edge (+ x w) scale) x0) (- (round-edge (+ y h) scale) y0)))

;; ---- popups ---------------------------------------------------------------------------------------

(define (popup-position anchor w h win #:placement [placement 'below] #:direction [direction 'ltr])
  (define rtl? (eq? direction 'rtl))
  (define (fit lo hi size v) (max lo (min v (- hi size))))
  ;; one axis: the popup goes after `after` (or before `before`), flipping when that side lacks room
  (define (side after before size lo hi prefer-after?)
    (define room-after (- hi after)) (define room-before (- before lo))
    (define after? (if prefer-after?
                       (or (>= room-after size) (>= room-after room-before))
                       (not (or (>= room-before size) (>= room-before room-after)))))
    (fit lo hi size (if after? after (- before size))))
  (define-values (wx wy wr wb) (values (rect-x win) (rect-y win) (rect-right win) (rect-bottom win)))
  (case placement
    [(below)
     (values (fit wx wr w (if rtl? (- (rect-right anchor) w) (rect-x anchor)))
             (side (rect-bottom anchor) (rect-y anchor) h wy wb #t))]
    [(right)
     (values (side (rect-right anchor) (rect-x anchor) w wx wr (not rtl?))
             (fit wy wb h (rect-y anchor)))]
    [(pointer)
     (values (side (rect-x anchor) (rect-x anchor) w wx wr (not rtl?))
             (side (rect-y anchor) (rect-y anchor) h wy wb #t))]
    [else (raise-argument-error 'popup-position "(or/c 'below 'right 'pointer)" placement)]))
