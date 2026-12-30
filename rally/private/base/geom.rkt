#lang racket/base
;; Geometry for the element tree (layer 0): sizes, rectangles, box constraints, and the rounding
;; that keeps neighbours from gapping or overlapping at fractional scales. Pure: no drawing.
;;
;;   (size w h)  (rect x y w h)                        immutable
;;   (constraints min-w max-w min-h max-h)                      box constraints; a max may be +inf.0
;;   tight  loose  unbounded  constraints-clamp  constraints-deflate  constraints-with-max  constraints-tight?
;;   rect-contains?  rect-intersect  rect-union  rect-translate  rect-empty?
;;   merge-damage                                       at most `max-damage` rectangles, near ones joined
;;   round-edge  place-rect                             edges, not sizes, rounded to device pixels
;;   (popup-position anchor w h win #:placement p #:direction d)  -> (values x y): where a popup of
;;       w x h goes beside the anchor rectangle, inside the window rectangle win. p: 'below (a
;;       menu under its button), 'right (a submenu beside its item), 'pointer (a context menu or
;;       a tooltip at a point: the anchor is that point, 0 x 0). It flips to the other side when
;;       its own side lacks room and the other has more, then shifts to stay inside. Right to left,
;;       'below aligns end edges and 'right opens to the left.
(require racket/list racket/math "contract.rkt")
;; The three structs check their fields where they are made (#:guard) and their accessors check what
;; they are given, so they need no contract around them: layout makes and reads thousands a frame.
(provide
 (struct-out size) (struct-out rect) (struct-out constraints)
 (contract-out
  [tight (-> real? real? constraints?)]
  [loose (-> real? real? constraints?)]
  [unbounded constraints?]
  [constraints-clamp (-> constraints? size? size?)]
  [constraints-deflate (-> constraints? real? real? constraints?)]
  [constraints-with-max (->* (constraints?) (#:w (or/c #f real?) #:h (or/c #f real?)) constraints?)]
  [constraints-tight? (-> constraints? boolean?)]
  [constraints-bounded-w? (-> constraints? boolean?)]
  [constraints-bounded-h? (-> constraints? boolean?)]
  [rect-contains? (-> rect? real? real? boolean?)]
  [rect-intersect (-> rect? rect? rect?)]
  [rect-union (-> rect? rect? rect?)]
  [rect-translate (-> rect? real? real? rect?)]
  [rect-empty? (-> rect? boolean?)]
  [rect-right (-> rect? real?)]
  [rect-bottom (-> rect? real?)]
  [merge-damage (-> (listof rect?) (listof rect?))]
  [max-damage exact-positive-integer?]
  [round-edge (-> real? (and/c real? positive?) real?)]
  [place-rect (-> real? real? real? real? (and/c real? positive?) rect?)]
  [popup-position (->* (rect? real? real? rect?)
                       (#:placement (or/c 'below 'right 'pointer)
                        #:direction (or/c 'ltr 'rtl))
                       (values real? real?))]))

;; Plain procedures: struct-guard/c makes the same check and added a millisecond to every frame.
(define (reals2 a b who)
  (unless (and (real? a) (real? b)) (raise-argument-error who "real? fields" (list a b)))
  (values a b))
(define (reals4 a b c d who)
  (unless (and (real? a) (real? b) (real? c) (real? d)) (raise-argument-error who "real? fields" (list a b c d)))
  (values a b c d))
(struct size (w h) #:transparent #:guard reals2)
(struct rect (x y w h) #:transparent #:guard reals4)
(struct constraints (min-w max-w min-h max-h) #:transparent #:guard reals4)

(define (tight w h) (constraints w w h h))
(define (loose w h) (constraints 0 w 0 h))
(define unbounded (constraints 0 +inf.0 0 +inf.0))
(define (constraints-tight? c) (and (= (constraints-min-w c) (constraints-max-w c)) (= (constraints-min-h c) (constraints-max-h c))))
(define (constraints-bounded-w? c) (< (constraints-max-w c) +inf.0))
(define (constraints-bounded-h? c) (< (constraints-max-h c) +inf.0))

;; s pulled inside c.
(define (constraints-clamp c s)
  (size (max (constraints-min-w c) (min (constraints-max-w c) (size-w s)))
        (max (constraints-min-h c) (min (constraints-max-h c) (size-h s)))))

;; c with dw, dh taken off every bound (padding, a border), never below 0.
(define (constraints-deflate c dw dh)
  (define (d v by) (if (= v +inf.0) v (max 0 (- v by))))
  (constraints (d (constraints-min-w c) dw) (d (constraints-max-w c) dw) (d (constraints-min-h c) dh) (d (constraints-max-h c) dh)))

;; c with its maxima replaced (#f keeps one), minima pulled down to fit.
(define (constraints-with-max c #:w [w #f] #:h [h #f])
  (define mw (or w (constraints-max-w c))) (define mh (or h (constraints-max-h c)))
  (constraints (min (constraints-min-w c) mw) mw (min (constraints-min-h c) mh) mh))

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

;; Damage as at most max-damage rectangles: empty ones dropped, any that touch or overlap joined when what
;; both cover is not much more than they do (a scroll bar's strip and a row that ends at it stay two: painting a
;; little twice costs less than painting all that lies between), and, while there are too many, the pair whose union adds the least area joined.
;; They are taken in one after the other, with never more than a few kept, so that the work grows with their number: every cell of a
;; table can change at once (rally #704).
(define max-damage 6)
(define max-kept 8)   ; while more come
(define (touch? a b)
  (and (<= (rect-x a) (rect-right b)) (<= (rect-x b) (rect-right a))
       (<= (rect-y a) (rect-bottom b)) (<= (rect-y b) (rect-bottom a))))
(define (area r) (* (rect-w r) (rect-h r)))
(define (area-of-both a b)   ; of their union
  (* (- (max (rect-right a) (rect-right b)) (min (rect-x a) (rect-x b)))
     (- (max (rect-bottom a) (rect-bottom b)) (min (rect-y a) (rect-y b)))))
;; What covers some rectangles is not much more than they are: each more rectangle is one more walk through the elements.
(define (worth-joining? whole-area their-area) (<= (* 4 whole-area) (* 5 their-area)))
(define (merge-damage rs)
  (define kept
    (for/fold ([kept '()]) ([r (in-list rs)] #:unless (rect-empty? r))
      (let loop ([r r] [kept kept])
        (define hit (findf (lambda (q) (and (touch? q r) (worth-joining? (area-of-both q r) (+ (area q) (area r))))) kept))
        (if hit (loop (rect-union hit r) (remq hit kept)) (join-nearest (cons r kept) max-kept)))))
  (define few (reverse (join-nearest kept max-damage)))
  (cond
    [(or (null? few) (null? (cdr few))) few]
    [else (define whole (foldl rect-union (car few) (cdr few)))
          (if (worth-joining? (area whole) (for/sum ([r (in-list few)]) (area r))) (list whole) few)]))
;; rs with the pair whose union adds the least area joined, until there are at most `most`.
(define (join-nearest rs most)
  (cond
    [(<= (length rs) most) rs]
    [else
     (define-values (_ a b)
       (for*/fold ([least +inf.0] [a (car rs)] [b (cadr rs)])
                  ([n (in-range (length rs))] [these (in-value (list-tail rs n))] [p (in-value (car these))] [q (in-list (cdr these))])
         (define cost (- (area-of-both p q) (area p) (area q)))
         (if (< cost least) (values cost p q) (values least a b))))
     (join-nearest (cons (rect-union a b) (remq a (remq b rs))) most)]))

;; v rounded to the nearest device pixel at `scale`, in logical units. A half always goes the same way: rounded to the even number, a
;; box of 59 pixels at 25.5 got 58, too few for what it draws (rally #688). It goes down, as a control puts its own text, so that a
;; label in the middle of a row lines up with the text of the button beside it.
(define (round-edge v scale)
  (define at (* v scale))
  ;; most edges are whole already, and layout asks four of every element: an exact 1/2 would allocate for each
  (/ (if (exact-integer? at) at (exact-ceiling (- at (if (flonum? at) 0.5 1/2)))) scale))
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
