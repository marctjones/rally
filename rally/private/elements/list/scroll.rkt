#lang racket/base
;; What moves the list: the wheel, the keys and its scroll bar (rally #312).
(require "../../base/geom.rkt" "../../tree/element.rkt" "../../mechanisms/item-source.rkt" "../../paint-kit/scroll-bar.rkt" "../../paint-kit/base.rkt"
         "../row-viewport.rkt" "kind.rkt" "rows.rkt" "geometry.rkt")
(provide move! seen bar-of on-bar? paint-bar scroll-to-index! list-view-scroll-to! realize-row! row-under scrolls)

;; Moves the rows: move is one of row-viewport.rkt's. A menu, a tab strip and a list box show every row, and have nothing to move.
(define (move! el move) (unless (measured? el) (viewport-move! (viewport-of el) move)))

;; The scroll bar goes down the end edge, below the headings, when not every row is in view. It is drawn in the margin that a row's
;; text keeps from the edge, so it takes no room from the rows, and none are laid out again when it comes and goes.
(define bar-width 8)
(define (seen el) (and (not (measured? el)) (viewport-seen (viewport-of el))))
;; a page keeps a row of what was in view
(define (page v way)
  (define usual (line-h (row-viewport-el v)))
  (list 'by (* way (max usual (- (row-viewport-view v) usual)))))
;; A menu, a tab strip and a list box show every row, so they have no bar.
(define (bar-of el) (viewport-bar el (lambda () (viewport-of el)) page #:shown? (lambda () (not (measured? el)))))
(define (on-bar? el x y)
  (and (>= y (rows-top el))
       (if (eq? (property el 'direction) 'rtl) (< x scroll-bar-reach) (>= x (- (rect-w (element-bounds el)) scroll-bar-reach)))
       (seen el)
       #t))
(define (paint-bar el g w)
  (define at ((scroll-bar-place (bar-of el))))
  (when at
    (draw-scroll-thumb! g el (if (eq? (property el 'direction) 'rtl) 2 (- w bar-width -2)) (+ (rows-top el) (car at) scroll-thumb-inset) 4 (- (cdr at) (* 2 scroll-thumb-inset))
                        (look-ref (element-look el) 'foreground))))
;; The row that is i now, wherever it is by the time that the list moves
(define (scroll-to-index! el i)
  (define key (key-at el i))
  (define (find)
    (define rs (list-view-rows el))
    (define now (if (and (< i (rows-count rs)) (equal? (source-row-key (rows-ref rs i)) key)) i (rows-index rs key)))
    (and now (quotient now (across el))))
  (move! el (list 'show find)))
(define (list-view-scroll-to! el key)
  (define i (rows-index (list-view-rows el) key))
  (when i (scroll-to-index! el i)))

(define (realize-row! el i)
  (when (and (exact-nonnegative-integer? i) (< i (n-rows el))) (scroll-to-index! el i)))
;; For a type's #:scrolls: by rows of the usual height, as the bar has them, until all have been measured
(define (scrolls el)
  (cond
    [(measured? el) #f]
    [else
     (define v (viewport-of el))
     (define at (viewport-seen v))
     (define most (if at (max 0 (* (line-h el) (- (row-viewport-n v) (cdr at)))) 0))
     (define b (element-bounds el))
     (bars-scrolling (rect 0 (rows-top el) (rect-w b) (row-viewport-view v)) (lambda (_dx dy) (unless (zero? dy) (move! el (list 'by dy))))
                     #:down (bar-of el) #:y (if at (* (car at) most) 0) #:y-max most)]))

;; The row that the pointer is on, for its look: none when it is on the scroll bar.
(define (row-under el x y) (and (not (on-bar? el x y)) (row-at el x y)))
