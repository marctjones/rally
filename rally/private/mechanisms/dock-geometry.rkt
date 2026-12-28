#lang racket/base
;; Where a dock layout's parts go in a rectangle, and what a drag there means (layer 2; rally #124):
;; the arithmetic of elements/dock.rkt, with no element in it, so property tests can cover it.
;;
;;   (dock-arrange layout w h #:strip strip-h #:divider width #:direction d)   -> spots, in reading order
;;       (group-spot path strip body)      a tab group's strip and the pane under it; a side panel that
;;                                         is closed or empty has none
;;       (divider-spot path index axis rect size lo hi sign)   the bar after the index-th child of the
;;                                         split at path, or, when index is #f, beside a side panel.
;;                                         size: the pixels it sets now, the child's or the panel's;
;;                                         lo hi: its limits; sign: 1 when moving the bar right or
;;                                         down adds to size, else -1
;;   (divider-edit layout spot size)       the dock-edit that gives the divider's part a new size, or #f
;;   (dock-drop layout spots w h x y pane insertion #:direction d)   what dropping pane at (x, y) does:
;;       (drop-target edit hint), hint the rectangle to mark, or #f where a drop changes nothing.
;;       (insertion path x) -> an index among the strip's other tabs and the x to mark
;;
;; Rectangles are in the dock's coordinates. Neighbours' edges are rounded together, so panes and
;; dividers tile the dock exactly.
(require "../base/contract.rkt" racket/list racket/match racket/math "../base/geom.rkt" "dock-layout.rkt")
(define dim/c (and/c real? (not/c negative?)))
(define direction/c (or/c 'ltr 'rtl))
(provide
 (contract-out
  [divider-width exact-positive-integer?]
  [min-pane exact-positive-integer?]
  [struct group-spot ([path dock-path/c] [strip rect?] [body rect?])]
  [struct divider-spot ([path dock-path/c] [index (or/c #f exact-nonnegative-integer?)] [axis symbol?]
                        [rect rect?] [size dim/c] [lo dim/c] [hi dim/c] [sign (or/c 1 -1)])]
  [struct drop-target ([edit dock-edit?] [hint rect?])]
  [dock-arrange (->* (dock-layout? dim/c dim/c) (#:strip dim/c #:divider dim/c #:direction direction/c)
                     (listof (or/c group-spot? divider-spot?)))]
  [divider-edit (-> dock-layout? divider-spot? real? (or/c #f dock-edit?))]
  [dock-drop (->* (dock-layout? list? dim/c dim/c real? real? any/c
                                (-> dock-path/c real? (values exact-nonnegative-integer? real?)))
                  (#:direction direction/c)
                  (or/c #f drop-target?))]))

(struct group-spot (path strip body) #:transparent)
(struct divider-spot (path index axis rect size lo hi sign) #:transparent)
(struct drop-target (edit hint) #:transparent)

(define divider-width 7)     ; all of it takes the pointer; split-pane's divider is as wide
(define min-pane 60)         ; a drag leaves each neighbour at least this, or half of what they share
(define min-center 100)      ; what the side panels leave the centre while there is room
(define edge-share 1/4)      ; how near a pane's edge a drop divides it
(define side-reach 24)       ; how near the dock's edge a drop opens a closed or empty side panel

(define (horizontal? axis) (eq? axis 'horizontal))
(define (extent r axis) (if (horizontal? axis) (rect-w r) (rect-h r)))
;; The part of r from `from`, `len` long, along axis.
(define (slice r axis from len)
  (if (horizontal? axis)
      (rect (+ (rect-x r) from) (rect-y r) len (rect-h r))
      (rect (rect-x r) (+ (rect-y r) from) (rect-w r) len)))

;; ---- arranging --------------------------------------------------------------------------------------

(define (dock-arrange l w0 h0 #:strip [strip 28] #:divider [bar divider-width] #:direction [direction 'ltr])
  (define w (inexact->exact w0)) (define h (inexact->exact h0))      ; so sizes in edits are whole numbers
  (define (shown side)
    (define s (dock-side-of l side))
    (and s (dock-side-open? s) (pair? (dock-panes (dock-side-content s))) s))
  (define start (shown 'start)) (define end (shown 'end)) (define bottom (shown 'bottom))
  (define whole (rect 0 0 w h))
  (define-values (start-spots right-of-start)
    (cut-side start whole #t strip bar (if end (+ (dock-side-size end) bar) 0)))
  (define-values (end-spots between) (cut-side end right-of-start #f strip bar 0))
  (define-values (bottom-spots middle) (cut-side bottom between #f strip bar 0))
  (define spots
    (append start-spots (arrange-node (dock-layout-center l) '(center) middle strip bar) bottom-spots end-spots))
  (if (eq? direction 'rtl) (map (lambda (s) (mirror s w)) spots) spots))

;; A side panel's spots, cut off room at its near or far edge, and the room left.
(define (cut-side side room near? strip bar reserved)
  (cond
    [(not side) (values '() room)]
    [else
     (define axis (if (eq? (dock-side-side side) 'bottom) 'vertical 'horizontal))
     (define total (extent room axis))
     (define avail (max 0 (- total bar)))
     (define hi (min avail (max min-pane (floor (- avail min-center reserved)))))
     (define lo (min min-pane hi))
     (define size (max lo (min hi (exact-round (dock-side-size side)))))
     (define rest (- avail size))
     (define bar-width (- total avail))
     (define-values (panel between left)
       (if near?
           (values (slice room axis 0 size) (slice room axis size bar-width) (slice room axis (+ size bar-width) rest))
           (values (slice room axis (+ rest bar-width) size) (slice room axis rest bar-width) (slice room axis 0 rest))))
     (define path (list (dock-side-side side)))
     (define spots (arrange-node (dock-side-content side) path panel strip bar))
     (define divider (divider-spot path #f axis between size lo hi (if near? 1 -1)))
     (values (if near? (append spots (list divider)) (cons divider spots)) left)]))

(define (arrange-node n path r strip divider-size)
  (match n
    [(? dock-tabs?)
     (define sh (if (null? (dock-tabs-panes n)) 0 (min strip (rect-h r))))
     (list (group-spot path (slice r 'vertical 0 sh) (slice r 'vertical sh (- (rect-h r) sh))))]
    [_
     (define axis (dock-split-axis n))
     (define children (dock-split-children n))
     (define bar (min divider-size (/ (extent r axis) (sub1 (length children)))))
     (define sizes (share (max 0 (- (extent r axis) (* bar (sub1 (length children))))) (dock-split-weights n)))
     (for/fold ([at 0] [spots '()] #:result (append* (reverse spots)))
               ([child (in-list children)] [size (in-list sizes)] [next (in-list (append (cdr sizes) '(#f)))]
                [i (in-naturals)])
       (define kid (arrange-node child (append path (list i)) (slice r axis at size) strip divider-size))
       (define divider
         (cond [next (define shared (+ size next))
                     (define lo (min min-pane (floor (/ shared 2))))
                     (list (divider-spot path i axis (slice r axis (+ at size) bar) size lo (- shared lo) 1))]
               [else '()]))
       (values (+ at size bar) (cons (append kid divider) spots)))]))

;; avail in proportion to weights: whole pixels, by rounding where each part ends, that add up to avail.
(define (share avail weights)
  (define total (apply + weights))
  (for/fold ([sum 0] [end 0] [sizes '()] #:result (reverse sizes))
            ([w (in-list weights)] [i (in-range (length weights) 0 -1)])
    (define sum* (+ sum w))
    (define end* (if (= i 1) avail (min avail (exact-round (* avail (/ sum* total))))))
    (values sum* end* (cons (- end* end) sizes))))

(define (mirror spot w)
  (define (flip r) (rect (- w (rect-x r) (rect-w r)) (rect-y r) (rect-w r) (rect-h r)))
  (match spot
    [(group-spot path strip body) (group-spot path (flip strip) (flip body))]
    [(divider-spot path index axis r size lo hi sign)
     (divider-spot path index axis (flip r) size lo hi (if (horizontal? axis) (- sign) sign))]))

;; ---- what a drag means --------------------------------------------------------------------------------

;; The two parts beside a split's divider share the weight they had, so no other part moves.
(define (divider-edit l spot size)
  (match-define (divider-spot path index _ _ _ lo hi _) spot)
  (define new (max lo (min hi size)))
  (define node (dock-node-at l path))
  (cond
    [(<= new 0) #f]
    [(not index) (dock-resize-side-edit (car path) new)]
    [(and (dock-split? node) (< (add1 index) (length (dock-split-weights node))) (< new (+ lo hi)))
     (define weights (dock-split-weights node))
     (define both (+ (list-ref weights index) (list-ref weights (add1 index))))
     (define first-weight (exact->inexact (* both (/ new (+ lo hi)))))
     (dock-resize-edit path (list-set (list-set weights index first-weight) (add1 index) (- both first-weight)))]
    [else #f]))

(define (dock-drop l spots w h x y pane insertion #:direction [direction 'ltr])
  (define-values (edit hint)
    (cond
      ;; a strip first: its tabs near the dock's edge stay reachable while a side panel is closed
      [(spot-under spots group-spot-strip x y)
       => (lambda (s)
            (define strip (group-spot-strip s))
            (define-values (index at) (insertion (group-spot-path s) x))
            (values (dock-move-tab-edit pane (group-spot-path s) index)
                    (rect (max (rect-x strip) (min at (- (rect-right strip) 2))) (rect-y strip) 2 (rect-h strip))))]
      [(side-under l spots w h x y direction)
       => (lambda (side)
            (define path (dock-first-group l side))
            (values (if path (join l pane path) (dock-move-tab-edit pane (list side) 0))
                    (side-hint l side w h direction)))]
      [(spot-under spots group-spot-body x y)
       => (lambda (s)
            (match-define (group-spot path _ body) s)
            (define edge (near-edge body x y))      ; left and right as seen; the layout has start and end
            (if edge
                (values (dock-split-edit pane path (if (eq? direction 'rtl) (case edge [(left) 'end] [(right) 'start] [else edge])
                                                  (case edge [(left) 'start] [(right) 'end] [else edge])))
                        (half body edge))
                (values (join l pane path) body)))]
      [else (values #f #f)]))
  (define after (and edit (dock-apply l edit)))
  ;; a dragged tab is already selected, so a drop that only selects it is none
  (and edit (not (equal? after l)) (not (equal? after (dock-apply l (dock-select-edit pane)))) (drop-target edit hint)))

;; pane as the last tab of the group at path.
(define (join l pane path)
  (dock-move-tab-edit pane path (length (remove pane (dock-tabs-panes (dock-node-at l path))))))
(define (spot-under spots part x y)
  (for/first ([s (in-list spots)] #:when (and (group-spot? s) (rect-contains? (part s) x y))) s))

;; The closed or empty side panel whose edge of the dock (x, y) is at, if any.
(define (side-under l spots w h x y direction)
  (define at (if (eq? direction 'rtl) (- w x) x))
  (for/first ([s (in-list '(start end bottom))]
              #:unless (for/or ([p (in-list spots)]) (and (group-spot? p) (eq? (car (group-spot-path p)) s)))
              #:when (and (rect-contains? (rect 0 0 w h) x y)
                          (case s
                            [(start) (< at side-reach)]
                            [(end) (> at (- w side-reach))]
                            [else (> y (- h side-reach))])))
    s))
(define (side-hint l side w h direction)
  (define size (let ([s (dock-side-of l side)]) (if s (dock-side-size s) 240)))
  (define across (min size (/ w 2))) (define down (min size (/ h 2)))
  (define left? (eq? side (if (eq? direction 'rtl) 'end 'start)))
  (cond [(eq? side 'bottom) (rect 0 (- h down) w down)]
        [left? (rect 0 0 across h)]
        [else (rect (- w across) 0 across h)]))

(define (near-edge r x y)
  (define fx (/ (- x (rect-x r)) (rect-w r))) (define fy (/ (- y (rect-y r)) (rect-h r)))
  (define nearest (argmin cdr `((left . ,fx) (right . ,(- 1 fx)) (top . ,fy) (bottom . ,(- 1 fy)))))
  (and (< (cdr nearest) edge-share) (car nearest)))
(define (half r edge)
  (define w (/ (rect-w r) 2)) (define h (/ (rect-h r) 2))
  (case edge
    [(left) (slice r 'horizontal 0 w)] [(right) (slice r 'horizontal w w)]
    [(top) (slice r 'vertical 0 h)] [else (slice r 'vertical h h)]))
