#lang racket/base
;; A long text drawn (layer 3; rally #600): the rows of a flow (mechanisms/text-flow.rkt) at a place. A text view says which, and what is under
;; them and over them.
;;   (draw-flow-row! g f row x y #:under)          a line's letters, with what its marks draw under and over them
;;   (draw-flow-box! g f row x y #:zoom)           what of its paragraph's box is behind a line
;;   (draw-flow-cells! g f row x y #:line #:guide #:closed #:over #:zoom)  a table's row: its cells' fills and the lines around them. line: the color of those that say
;;       none; guide: of a faint line where the table has none, for who edits it, or #f. closed: how far below the row's top a page that it goes over starts and ends, each
;;       #f where it does not: a line closes the table there
;;   zoom: how much larger than it says the surface is drawn, 1 when not said. A line is then a whole number of units wide, one at least, as it is seen;
;;       otherwise the same line would be wide in one place and thin in another, or lost
;;   (draw-flow-text! g f s style x baseline #:right?)   a short text of the view's own
(require "../base/contract.rkt" racket/match racket/math racket/string "../base/geom.rkt" "../base/rich-text.rkt"
         (only-in "../base/text-lib.rkt" text-table-row-count text-table-line text-table-lines-said? text-table-row-lines-said?) "../drawing/color.rkt" "../drawing/gfx.rkt"
         "../drawing/text-layout.rkt" "../drawing/text-style.rkt" "../tree/text-decoration.rkt" "../mechanisms/text-flow/flow.rkt"
         "../mechanisms/text-flow/tables.rkt" "../mechanisms/text-flow/rows.rkt" "../mechanisms/text-flow/cells.rkt")
(provide
 (contract-out
  [draw-flow-cells! (->* (gfx? text-flow? flow-row? real? real? #:line (or/c #f color/c)) (#:guide (or/c #f color/c) #:closed (cons/c (or/c #f real?) (or/c #f real?)) #:over (-> text-table-cell? rect? any) #:zoom (and/c rational? positive?)) void?)]
  [draw-flow-box! (->* (gfx? text-flow? flow-line? real? real?) (#:zoom (and/c rational? positive?)) void?)]
  [draw-flow-row! (->* (gfx? text-flow? flow-line? real? real?) (#:under (-> any)) void?)]
  [draw-flow-text! (-> gfx? text-flow? string? (or/c #f symbol? text-style?) real? real? #:right? boolean? void?)]))

;; A table's row at x, y: each cell's fill, then what over draws in the cell's part of the row, then the lines around them.
;; Its text is drawn a line at a time, by draw-flow-row!.
(define (draw-flow-cells! g f r x y #:line line #:guide [guide #f] #:closed [closed '(#f . #f)] #:over [over void] #:zoom [zoom 1])
  (define thin (seen-width 1 zoom))
  (when (table-row? r)
    (define cells (flow-row-cells r))
    (define h (flow-row-height r)) (define i (flow-row-index r))
    (define last? (= (add1 i) (vector-length (table-rows (table-row-layout r)))))
    (for ([c (in-list cells)])
      (define b (rect-translate (flow-cell-bounds c) x y))
      (define fill (fill-color f (hash-ref (text-table-cell-properties (flow-cell-cell c)) 'fill #f)))
      (when fill (fill-rect! g fill (rect-x b) (rect-y b) (rect-w b) (rect-h b)))
      (over (flow-cell-cell c) b))
    (define t (flow-row-table r))
    (cond
      [(or (text-table-lines-said? t) (text-table-row-lines-said? t i)) (draw-lines! g f r x y line guide closed zoom)]
      [line
       (for ([c (in-list cells)])
         (define b (rect-translate (flow-cell-bounds c) x y))
         (fill-rect! g line (rect-x b) (rect-y b) thin (rect-h b))
         (when (= (text-table-cell-row (flow-cell-cell c)) i) (fill-rect! g line (rect-x b) (rect-y b) (rect-w b) thin))
         (when last? (fill-rect! g line (rect-x b) (+ y (- h thin)) (rect-w b) thin)))
       (fill-rect! g line (+ x (- (flow-row-right r) thin)) y thin h)
       (define left (for/fold ([left (flow-row-right r)]) ([c (in-list cells)]) (min left (rect-x (flow-cell-bounds c)))))
       (define (close! at) (when at (fill-rect! g line (+ x left) (+ y at) (- (flow-row-right r) left) thin)))
       (close! (car closed)) (close! (and (cdr closed) (- (cdr closed) thin)))])))
;; The lines of a table that says which: each place of the grid has its own. One is drawn into its cell from the cell's edge on, as wide as it
;; is, the wide ones last, so what is wider than the room that the table keeps for lines takes of the margins; at the table's right and bottom from there inwards.
(define (draw-lines! g f r x y line guide closed zoom)
  (define thin (seen-width 1 zoom))
  (define l (table-row-layout r))
  (define-values (t i h) (values (table-layout-table l) (flow-row-index r) (flow-row-height r)))
  (define n (text-table-column-count t))
  (define-values (edges mirror) (values (table-layout-edges l) (table-layout-mirror l)))
  (define (place k) (+ x (if mirror (- mirror (vector-ref edges k)) (vector-ref edges k))))
  (define right (+ x (flow-row-right r)))
  (define last-place (if mirror 0 n))      ; the place at the right end
  (define lines '())     ; what is to be drawn, each (list width color x y w h)
  (define (draw! at rectangle)    ; rectangle: of a width -> x y w h
    (define-values (width color)
      (cond [(pair? at) (values (seen-width (round (* (text-flow-zoom f) (car at))) zoom) (if (cdr at) (fill-color f (cdr at)) line))] [(eq? at 'none) (values thin guide)] [else (values thin #f)]))
    (when color (set! lines (cons (list* width color (call-with-values (lambda () (rectangle width)) list)) lines))))
  (for ([c (in-range n)])
    (define-values (from to) (let ([a (place c)] [b (place (add1 c))]) (values (min a b) (max a b))))
    (define end (if (= last-place (if mirror c (add1 c))) right to))
    (draw! (text-table-line t i c 'top) (lambda (w) (values from y (- end from) w)))
    ;; the line of the whole cell, where a page ends in one that goes over several rows
    (define (closing side)
      (or (text-table-line t i c side)
          (let* ([cell (text-table-cell-ref t i c)] [top (text-table-cell-row cell)])
            (text-table-line t (if (eq? side 'top) top (+ top (text-table-cell-row-span cell) -1)) c side))))
    (when (car closed) (draw! (closing 'top) (lambda (w) (values from (+ y (car closed)) (- end from) w))))
    (when (cdr closed) (draw! (closing 'bottom) (lambda (w) (values from (+ y (- (cdr closed) w)) (- end from) w))))
    (when (= (add1 i) (text-table-row-count t))
      (draw! (text-table-line t i c 'bottom) (lambda (w) (values from (+ y (- h w)) (- end from) w)))))
  (for ([k (in-range (add1 n))])
    (define at (if (= k 0) (text-table-line t i 0 'start) (text-table-line t i (sub1 k) 'end)))
    (draw! at (lambda (w) (values (if (= k last-place) (- right w) (place k)) y w h))))
  (for ([l (in-list (sort (reverse lines) < #:key car))]) (apply fill-rect! g (cdr l))))
(define (seen-width w zoom) (/ (max 1 (round (* zoom w))) zoom))
(define (draw-flow-box! g f r x y #:zoom [zoom 1])
  (define b (piece-box (flow-row-piece r)))
  (when b
    (define-values (first? last?) (values (and (flow-row-first? r) (not (frame-above? b))) (and (flow-row-last? r) (not (frame-below? b)))))
    (define top (+ y (if first? (- (flow-row-space-before r) (text-row-pad-above r)) 0)))
    (define bottom (+ y (- (flow-row-height r) (if last? (- (flow-row-space-after r) (text-row-pad-below r)) 0))))
    (define-values (over right under left) (apply values (for/list ([l (in-list (frame-lines b))]) (and l (cons (if (and (> (car l) 0) (not (= zoom 1))) (seen-width (car l) zoom) (car l)) (cdr l))))))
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
