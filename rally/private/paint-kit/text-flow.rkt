#lang racket/base
;; A long text drawn (layer 3; rally #600): the rows of a flow (mechanisms/text-flow.rkt) at a place. A text view says which, and what is under
;; them and over them.
;;   (draw-flow-row! g f row x y #:under)          a line's letters, with what its marks draw under and over them
;;   (draw-flow-box! g f row x y)                  what of its paragraph's box is behind a line
;;   (draw-flow-cells! g f row x y #:line #:over)  a table's row: its cells' fills and the lines around them
;;   (draw-flow-text! g f s style x baseline #:right?)   a short text of the view's own
(require "../base/contract.rkt" racket/match racket/math racket/string "../base/geom.rkt" "../base/rich-text.rkt" "../drawing/color.rkt" "../drawing/gfx.rkt"
         "../drawing/text-layout.rkt" "../drawing/text-style.rkt" "../tree/text-decoration.rkt" "../mechanisms/text-flow/flow.rkt"
         "../mechanisms/text-flow/tables.rkt" "../mechanisms/text-flow/rows.rkt" "../mechanisms/text-flow/cells.rkt")
(provide
 (contract-out
  [draw-flow-cells! (->* (gfx? text-flow? flow-row? real? real? #:line (or/c #f color/c)) (#:over (-> text-table-cell? rect? any)) void?)]
  [draw-flow-box! (-> gfx? text-flow? flow-line? real? real? void?)]
  [draw-flow-row! (->* (gfx? text-flow? flow-line? real? real?) (#:under (-> any)) void?)]
  [draw-flow-text! (-> gfx? text-flow? string? (or/c #f symbol? text-style?) real? real? #:right? boolean? void?)]))

;; A table's row at x, y: each cell's fill, then what over draws in the cell's part of the row, then the lines around them.
;; Its text is drawn a line at a time, by draw-flow-row!.
(define (draw-flow-cells! g f r x y #:line line #:over [over void])
  (when (table-row? r)
    (define cells (flow-row-cells r))
    (define h (flow-row-height r)) (define i (flow-row-index r))
    (define last? (= (add1 i) (vector-length (table-rows (table-row-layout r)))))
    (for ([c (in-list cells)])
      (define b (rect-translate (flow-cell-bounds c) x y))
      (define fill (fill-color f (hash-ref (text-table-cell-properties (flow-cell-cell c)) 'fill #f)))
      (when fill (fill-rect! g fill (rect-x b) (rect-y b) (rect-w b) (rect-h b)))
      (over (flow-cell-cell c) b))
    (when line
      (for ([c (in-list cells)])
        (define b (rect-translate (flow-cell-bounds c) x y))
        (fill-rect! g line (rect-x b) (rect-y b) rule (rect-h b))
        (when (= (text-table-cell-row (flow-cell-cell c)) i) (fill-rect! g line (rect-x b) (rect-y b) (rect-w b) rule))
        (when last? (fill-rect! g line (rect-x b) (+ y (- h rule)) (rect-w b) rule)))
      (fill-rect! g line (+ x (- (flow-row-right r) rule)) y rule h))))
(define (draw-flow-box! g f r x y)
  (define b (piece-box (flow-row-piece r)))
  (when b
    (define-values (first? last?) (values (and (flow-row-first? r) (not (frame-above? b))) (and (flow-row-last? r) (not (frame-below? b)))))
    (define top (+ y (if first? (- (flow-row-space-before r) (text-row-pad-above r)) 0)))
    (define bottom (+ y (- (flow-row-height r) (if last? (- (flow-row-space-after r) (text-row-pad-below r)) 0))))
    (define-values (over right under left) (apply values (frame-lines b)))
    (define from (+ x (frame-left b)))
    (define to (+ x (or (frame-right b) (+ (flow-row-width r) (if (or right (frame-ground b)) (+ (frame-pad f) (if right (car right) 0)) 0)))))
    (define-values (w h) (values (max 0 (- to from)) (max 0 (- bottom top))))
    (when (frame-ground b) (fill-rect! g (frame-ground b) from top w h))
    (when left (fill-rect! g (cdr left) from top (car left) h))
    (when right (fill-rect! g (cdr right) (- to (car right)) top (car right) h))
    (when (and first? over) (fill-rect! g (cdr over) from top w (car over)))
    (when (and last? under) (fill-rect! g (cdr under) from (- bottom (car under)) w (car under)))))

;; The row's text at x, y (its top left corner), its marks' backgrounds under it and lines over it.
;; under: called between the two, to draw what lies under the text and over the backgrounds: the selection.
(define (draw-flow-row! g f r x y #:under [under void])
  (define p (flow-row-piece r)) (define ln (text-row-line r))
  (define h (flow-row-line-height r)) (define line-y (+ y (flow-row-space-before r)))
  (define top (+ y (text-row-above r)))
  (define baseline (+ y (flow-row-baseline r)))
  ;; proc: called with each stretch of the row that has a value, its x and its width. Neighbours of one value are one
  ;; stretch, so a match over a keyword and a string is one rectangle.
  (define (each-span value-of proc)
    (for* ([v (in-list (stretches (piece-paints p) value-of))]
           [s (in-list (shown-spans p r (vector-ref v 0) (vector-ref v 1)))])
      (proc (vector-ref v 2) (+ x (car s)) (cdr s))))
  (each-span (lambda (pt) (text-style-background (paint-style pt)))
             (lambda (bg sx w) (fill-rect! g (flow-color f bg) sx line-y w h)))
  (under)
  (define prefix (flow-row-prefix r))
  ;; it goes with the letters it stands before
  (when prefix
    (draw-flow-text! g f prefix (piece-prefix-style p) (+ x (piece-prefix-x p) (text-row-aligned r)) baseline
                     #:right? (and (flow-row-rtl? r) (text-flow-width f) #t)))
  (draw-text-layout-line! g (piece-layout p) (flow-row-index r) (+ x (row-shift r)) top)
  (for* ([t (in-list (piece-tabs p))] [s (in-list (shown-spans p r (vector-ref t 0) (add1 (vector-ref t 0))))])
    (draw-leader! g f (vector-ref t 1) (vector-ref t 2) x (car s) (cdr s) baseline))
  (for ([b (in-list (flow-row-shown r))])
    (define c (flow-shown-content b)) (define at (flow-shown-bounds b))
    (when (inline-image? c)
      (draw-image! g (inline-image-picture c) (+ x (rect-x at)) (+ y (rect-y at)) #:size (cons (rect-w at) (rect-h at)))))
  (define ((ink-when has?) pt) (and (has? (paint-style pt)) (paint-ink pt)))
  (define under-y (+ (round baseline) 2))
  (each-span (ink-when (lambda (st) (eq? (text-style-underline st) 'line))) (lambda (ink sx w) (fill-rect! g ink sx under-y w 1)))
  (each-span (ink-when (lambda (st) (eq? (text-style-underline st) 'wavy))) (lambda (ink sx w) (draw-wave! g ink sx under-y w)))
  (each-span (ink-when (lambda (st) (eq? (text-style-strike st) 'line)))
             (lambda (ink sx w) (fill-rect! g ink sx (round (- baseline (* 0.28 (layout-line-height ln)))) w 1))))
;; Dots or a line from `from` on, `width` long, in a row at x. The dots of all rows stand one below another.
(define (draw-leader! g f leader style x from width baseline)
  (case leader
    [(line) (fill-rect! g (flow-style-ink f style) (+ x from) (+ (round baseline) 2) width 1)]
    [else
     (define (dots n) (string-append* (for/list ([_ (in-range n)]) ".\u00A0")))
     (define apart (/ (text-layout-width (lay-plain f (dots 10) style)) 10))
     (define first-dot (exact-ceiling (/ (+ from 2) apart)))
     (define n (- (exact-floor (/ (+ from width -2) apart)) first-dot))
     (when (> n 0) (draw-flow-text! g f (dots n) style (+ x (* first-dot apart)) baseline #:right? #f))]))
;; Where value-of says something of the paints, in their order: a list of (vector from to value).
(define (stretches paints value-of)
  (reverse
   (for*/fold ([out '()]) ([pt (in-list paints)] [v (in-value (value-of pt))] #:when v)
     (match out
       [(cons (vector from to (== v)) before) #:when (= to (paint-from pt)) (cons (vector from (paint-to pt) v) before)]
       [_ (cons (vector (paint-from pt) (paint-to pt) v) out)]))))
(define (draw-wave! g ink x y w)
  (for ([i (in-range 0 (ceiling (/ w 2)))])
    (fill-rect! g ink (+ x (* 2 i)) (+ y (if (even? i) 0 1)) (min 2 (- w (* 2 i))) 1)))

;; A short text of the view's own, a prefix or a line number, on a baseline; with right?, x is where it ends.
(define (draw-flow-text! g f s style x baseline #:right? right?)
  (define l (lay-plain f s style))
  (define ln (car (text-layout-lines l)))
  (draw-text-layout! g l (if right? (- x (text-layout-width l)) x) (- baseline (layout-line-baseline ln))))
