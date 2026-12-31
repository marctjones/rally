#lang racket/base
;; A long text drawn (layer 3; rally #600): the rows of a flow (mechanisms/text-flow.rkt) at a place. A text view says which, and what is under
;; them and over them.
;;   (draw-flow-row! g f row x y #:under)          a line's letters, with what its marks draw under and over them
;;   (draw-flow-row-in-parts! g f row x y under part letters)    the same on a page of a PDF (rally #766), for Rally's own text view, in the submodule in-parts:
;;       part is called with 'marker or 'text, and a thunk that draws that; letters gives, while the text is drawn, what in it is a part of its own, as
;;       (list from to part) of the text
;;   (draw-flow-box! g f row x y #:zoom)           what of its paragraph's box is behind a line
;;   (draw-flow-cells! g f row x y #:line #:guide #:closed #:over #:zoom)  a table's row: its cells' fills and the lines around them. line: the color of those that say
;;       none; guide: of a faint line where the table has none, for who edits it, or #f. closed: how far below the row's top a page that it goes over starts and ends, each
;;       #f where it does not: a line closes the table there
;;   zoom: how much larger than it says the surface is drawn, 1 when not said. A line is then a whole number of units wide, one at least, as it is seen;
;;       otherwise the same line would be wide in one place and thin in another, or lost
;;   (draw-flow-text! g f s style x baseline #:right?)   a short text of the view's own
(require "../base/contract.rkt" racket/match racket/math racket/string "../base/geom.rkt" "../base/rich-text.rkt"
         (only-in "../base/text-lib.rkt" text-table-row-count text-table-line text-table-lines-said? text-table-row-lines-said?) "../drawing/color.rkt" "../drawing/gfx.rkt" (submod "../drawing/gfx.rkt" recording) (only-in racket/list append*)
         (only-in "../mechanisms/text-flow/shown.rkt" text->shown)
         "../drawing/text-layout.rkt" "../drawing/text-style.rkt" "../tree/text-decoration.rkt" "../mechanisms/text-flow/flow.rkt"
         "../mechanisms/text-flow/tables.rkt" "../mechanisms/text-flow/rows.rkt" "../mechanisms/text-flow/cells.rkt" (only-in "base.rkt" draw-wave! draw-dots!))
(provide
 (contract-out
  [draw-flow-cells! (->* (gfx? text-flow? flow-row? real? real? #:line (or/c #f color/c)) (#:guide (or/c #f color/c) #:closed (cons/c (or/c #f real?) (or/c #f real?)) #:over (-> text-table-cell? rect? any) #:zoom (and/c rational? positive?)) void?)]
  [draw-flow-box! (->* (gfx? text-flow? flow-line? real? real?) (#:zoom (and/c rational? positive?)) void?)]
  [draw-flow-row! (->* (gfx? text-flow? flow-line? real? real?) (#:under (-> any)) void?)]
  [draw-flow-text! (-> gfx? text-flow? string? (or/c #f symbol? text-style?) real? real? #:right? boolean? void?)]))
(module+ in-parts (provide (contract-out [draw-flow-row-in-parts! (-> gfx? text-flow? flow-line? real? real? (-> any) (or/c #f (-> symbol? (-> any) any)) (-> any) void?)])))

;; A table's row at x, y: each cell's fill, then what over draws in the cell's part of the row, then the lines around them.
;; Its text is drawn a line at a time, by draw-flow-row!.
(define (draw-flow-cells! g f r x y #:line line #:guide [guide #f] #:closed [closed '(#f . #f)] #:over [over void] #:zoom [zoom 1])
  (define thin (seen-width 1 1 zoom))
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
;; Between the two of a double line the ground shows, and no line that is not wider goes across: where two double ones meet, their gaps do.
(struct drawn-line (width color kind across? x y w h))
;; the parts of a double line: how wide each of the two is, and what is between them
(define (double-parts w zoom) (let ([part (seen-width (/ w 3) 1 zoom)]) (values part (max 0 (- w part part)))))
(define (draw-lines! g f r x y line guide closed zoom)
  (define thin (seen-width 1 1 zoom))
  (define l (table-row-layout r))
  (define-values (t i h) (values (table-layout-table l) (flow-row-index r) (flow-row-height r)))
  (define n (text-table-column-count t))
  (define-values (edges mirror) (values (table-layout-edges l) (table-layout-mirror l)))
  (define (place k) (+ x (if mirror (- mirror (vector-ref edges k)) (vector-ref edges k))))
  (define right (+ x (flow-row-right r)))
  (define last-place (if mirror 0 n))      ; the place at the right end
  (define (double? at) (and (pair? at) (eq? (caddr at) 'double)))
  (define (width-of at) (if (pair? at) (seen-width (round (* (text-flow-zoom f) (car at))) (if (double? at) 3 1) zoom) 0))
  ;; how far a gap keeps from the end of its line, where this one ends it: no further than its outer half, if it is double
  (define (kept at) (if (double? at) (let-values ([(part _gap) (double-parts (width-of at) zoom)]) part) (width-of at)))
  (define-values (lines gaps) (values '() '()))     ; what is to be drawn, and the gaps, each a drawn-line
  (define (draw! at across? rectangle [from 0] [to 0])    ; rectangle: of a width -> x y w h. from, to: how far its gap keeps from its ends
    (define-values (width color kind)
      (cond [(pair? at) (values (width-of at) (if (cadr at) (fill-color f (cadr at)) line) (caddr at))]
            [(eq? at 'none) (values thin guide 'solid)]
            [else (values thin #f #f)]))
    (when color
      (define-values (x y w h) (rectangle width))
      (define (add! kind x y w h) (set! lines (cons (drawn-line width color kind across? x y w h) lines)))
      (cond
        [(eq? kind 'double)
         (define-values (part gap) (double-parts width zoom))
         (define far (+ part gap))
         (cond [across? (add! 'solid x y w part) (add! 'solid x (+ y far) w part)
                        (set! gaps (cons (drawn-line width #f kind #t (+ x from) (+ y part) (- w from to) gap) gaps))]
               [else (add! 'solid x y part h) (add! 'solid (+ x far) y part h)
                     (set! gaps (cons (drawn-line width #f kind #f (+ x part) (+ y from) gap (- h from to)) gaps))])]
        [else (add! kind x y w h)])))
  (define last? (= (add1 i) (text-table-row-count t)))
  (define (side-line k) (if (= k 0) (text-table-line t i 0 'start) (text-table-line t i (sub1 k) 'end)))    ; the one at the k-th place
  (for ([c (in-range n)])
    (define-values (a b) (let ([a (place c)] [b (place (add1 c))]) (values (min a b) (max a b))))
    (define end (if (= last-place (if mirror c (add1 c))) right b))
    (define left-place (if mirror (add1 c) c))
    (define (level! at side rectangle)
      ;; the same line in the column on its left
      (define beside (let ([c (if mirror (add1 c) (sub1 c))]) (and (< -1 c n) (text-table-line t i c side))))
      (draw! at #t rectangle
             (if (double? beside) 0 (kept (side-line left-place)))
             (if (= end right) (kept (side-line last-place)) 0)))
    (level! (text-table-line t i c 'top) 'top (lambda (w) (values a y (- end a) w)))
    ;; the line of the whole cell, where a page ends in one that goes over several rows
    (define (closing side)
      (or (text-table-line t i c side)
          (let* ([cell (text-table-cell-ref t i c)] [top (text-table-cell-row cell)])
            (text-table-line t (if (eq? side 'top) top (+ top (text-table-cell-row-span cell) -1)) c side))))
    (when (car closed) (level! (closing 'top) 'top (lambda (w) (values a (+ y (car closed)) (- end a) w))))
    (when (cdr closed) (level! (closing 'bottom) 'bottom (lambda (w) (values a (+ y (- (cdr closed) w)) (- end a) w))))
    (when last? (level! (text-table-line t i c 'bottom) 'bottom (lambda (w) (values a (+ y (- h w)) (- end a) w)))))
  (for ([k (in-range (add1 n))])
    ;; the widest of what a gap ends at, in the columns at both sides
    (define (ends side) (apply max (for/list ([c (in-list (list (sub1 k) k))] #:when (< -1 c n)) (kept (text-table-line t i c side)))))
    (define above (and (> i 0) (if (= k 0) (text-table-line t (sub1 i) 0 'start) (text-table-line t (sub1 i) (sub1 k) 'end))))
    (draw! (side-line k) #f (lambda (w) (values (if (= k last-place) (- right w) (place k)) y w h))
           (if (double? above) 0 (ends 'top))
           (if last? (ends 'bottom) 0)))
  (for ([d (in-list (sort (reverse lines) < #:key drawn-line-width))]) (draw-between-gaps! g d gaps x y)))
;; A line without what of it is in the gap of a double one that goes the other way and is as wide or wider.
(define (draw-between-gaps! g d gaps x0 y0)
  (define across? (drawn-line-across? d))
  (define-values (x y w h) (values (drawn-line-x d) (drawn-line-y d) (drawn-line-w d) (drawn-line-h d)))
  (define-values (from to) (if across? (values x (+ x w)) (values y (+ y h))))
  (define cuts     ; (cons from to), the first one first
    (sort (for/list ([gap (in-list gaps)]
                     #:unless (eq? (drawn-line-across? gap) across?)
                     #:when (and (>= (drawn-line-width gap) (drawn-line-width d))
                                 (< (drawn-line-x gap) (+ x w)) (> (+ (drawn-line-x gap) (drawn-line-w gap)) x)
                                 (< (drawn-line-y gap) (+ y h)) (> (+ (drawn-line-y gap) (drawn-line-h gap)) y)))
            (if across?
                (cons (drawn-line-x gap) (+ (drawn-line-x gap) (drawn-line-w gap)))
                (cons (drawn-line-y gap) (+ (drawn-line-y gap) (drawn-line-h gap)))))
          < #:key car))
  (define (piece! a b)
    (when (> b a)
      (if across?
          (draw-stroke! g (drawn-line-kind d) (drawn-line-color d) #t a y (- b a) h (- a x0))
          (draw-stroke! g (drawn-line-kind d) (drawn-line-color d) #f x a w (- b a) (- a y0)))))
  (piece! (for/fold ([at from]) ([cut (in-list cuts)]) (piece! at (car cut)) (max at (cdr cut))) to))
;; A line as a rectangle of one color, or in dashes or dots. along: how far its start is from where its pattern does, so that the lines of
;; neighbours are one.
(define (draw-stroke! g kind color across? x y w h along)
  (define width (if across? h w))
  (define-values (on off) (case kind [(dashed) (values (* 3 width) (* 2 width))] [(dotted) (values width width)] [else (values #f #f)]))
  (cond
    [(not on) (fill-rect! g color x y w h)]
    [across? (stroke-line! g color width x (+ y (/ h 2)) (+ x w) (+ y (/ h 2)) #:dash (list on off) #:dash-offset along)]
    [else (stroke-line! g color width (+ x (/ w 2)) y (+ x (/ w 2)) (+ y h) #:dash (list on off) #:dash-offset along)]))
;; w as it is seen, in whole units, no fewer than least.
(define (seen-width w least zoom) (/ (max least (round (* zoom w))) zoom))
(define (draw-flow-box! g f r x y #:zoom [zoom 1])
  (define b (piece-box (flow-row-piece r)))
  (when b
    (define-values (first? last?) (values (and (flow-row-first? r) (not (frame-above? b))) (and (flow-row-last? r) (not (frame-below? b)))))
    (define top (+ y (if first? (- (flow-row-space-before r) (text-row-pad-above r)) (text-row-cleared r))))
    (define bottom (+ y (- (flow-row-height r) (if last? (- (flow-row-space-after r) (text-row-pad-below r)) (text-row-cleared-below r)))))
    (define-values (over right under left) (apply values (for/list ([l (in-list (frame-lines b))]) (and l (cons (if (and (> (car l) 0) (not (= zoom 1))) (seen-width (car l) 1 zoom) (car l)) (cdr l))))))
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
(define (draw-flow-row! g f r x y #:under [under void]) (draw-flow-row-in-parts! g f r x y under #f void))
(define (draw-flow-row-in-parts! g f r x y under part letters)
  (define (as what thunk) (if part (part what thunk) (thunk)))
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
    (as 'marker
        (lambda ()
          (draw-flow-text! g f prefix (piece-prefix-style p) (+ x (piece-prefix-x p) (text-row-aligned r)) baseline
                           #:right? (and (flow-row-rtl? r) (text-flow-width f) #t)))))
  (define (text!) (draw-text-layout-line! g (piece-layout p) (flow-row-index r) (+ x (row-shift r)) top))
  (as 'text
      (lambda ()
        (define own (if part (letters) '()))
        (if (null? own) (text!)
            (draw-in-parts! g (append* (for/list ([l (in-list own)]) (list (cons (text->shown (piece-segs p) (block-start p) (car l) 'after) (caddr l))
                                                                            (cons (text->shown (piece-segs p) (block-start p) (cadr l) 'before) #f))))
                            text!))))
  (for* ([t (in-list (piece-tabs p))] [s (in-list (shown-spans p r (vector-ref t 0) (add1 (vector-ref t 0))))])
    (draw-leader! g f (vector-ref t 1) (vector-ref t 2) x (car s) (cdr s) baseline))
  (for ([b (in-list (flow-row-shown r))])
    (define c (flow-shown-content b)) (define at (flow-shown-bounds b))
    (when (inline-image? c)
      (define (image!) (draw-image! g (inline-image-picture c) (+ x (rect-x at)) (+ y (rect-y at)) #:size (cons (rect-w at) (rect-h at))))
      (define about (inline-image-description c))
      (cond [(not part) (image!)]
            [(equal? about "") (draw-decoration! g image!)]
            [else (part 'text (lambda () (draw-marked! g (list 'image (flow-shown-from b)) 'Figure image! #:alt about #:leaf? #t)))])))
  (define ((line-ink kind) pt)
    (define st (paint-style pt))
    (and (eq? (text-style-underline st) kind)
         (let ([own (text-style-underline-color st)]) (if own (flow-color f own) (paint-ink pt)))))
  (define under-y (+ (round baseline) 2))
  (each-span (line-ink 'line) (lambda (ink sx w) (fill-rect! g ink sx under-y w 1)))
  (each-span (line-ink 'wavy) (lambda (ink sx w) (draw-wave! g ink sx under-y w)))
  (each-span (line-ink 'dotted) (lambda (ink sx w) (draw-dots! g ink sx under-y w)))
  (each-span (lambda (pt) (and (eq? (text-style-strike (paint-style pt)) 'line) (paint-ink pt)))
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

;; A short text of the view's own, a prefix or a line number, on a baseline; with right?, x is where it ends.
(define (draw-flow-text! g f s style x baseline #:right? right?)
  (define l (lay-plain f s style))
  (define ln (car (text-layout-lines l)))
  (draw-text-layout! g l (if right? (- x (text-layout-width l)) x) (- baseline (layout-line-baseline ln))))
