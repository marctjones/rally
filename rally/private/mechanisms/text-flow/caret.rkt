#lang racket/base
;; The caret's steps, as read and as drawn, in one flow and from a table's cell to the next.
(require racket/list "../../base/text-lib.rkt" "../../base/rich-text.rkt" "../../drawing/text-layout.rkt"
         "flow.rkt" "tables.rkt" "shown.rkt" "rows.rkt" "cells.rkt")
(provide flow-hidden-range flow-cell-range flow-stop flow-step flow-move)

;; The unit that hides a line break in [from, to), as (cons from to): the fold that keeps two lines on one row.
(define (flow-hidden-range f0 from to)
  (define f (flow-for f0 from))
  (for/first ([u (in-list (units-in f from to))] #:when (and (< (unit-from u) to) (> (unit-to u) from)))
    (cons (unit-from u) (unit-to u))))

;; The caret's steps in one flow; flow-step and flow-move (below, with the tables) go from one cell to the next.
;; One character on in reading order. Something shown in place of text is one step; what is hidden is none, so the
;; step goes on to the next character that shows.
(define (step f pos dir)
  (define t (text-flow-text f)) (define least (low-of f)) (define len (high-of f))
  (define forward? (eq? dir 'forward))
  (let loop ([pos pos])
    (cond
      [(if forward? (>= pos len) (<= pos least)) (if forward? len least)]
      [else
       (define u (unit-over f (if forward? pos (sub1 pos))))
       (cond
         [(and u (visible-unit? u)) ((if forward? unit-to unit-from) u)]
         [u (loop ((if forward? unit-to unit-from) u))]
         [else
          (define from (max least (- pos 64))) (define to (min len (+ pos 64)))
          (define s (rope-ref-string t from to))
          (+ from (if forward? (grapheme-next s (- pos from)) (grapheme-previous s (- pos from))))])])))

;; One character left or right as drawn. At a line's end it goes on, in reading order, to the next line.
;; from: the row that the caret leaves, where that is another than the one pos is looked for in.
(define (move f pos affinity dir #:from [from #f])
  (cond [(not (at-break? f pos affinity)) (one-step f pos affinity dir from)]
        [from (values (sub1 pos) 'after)]
        [else (one-step f (sub1 pos) 'after dir #f)]))
(define (one-step f pos affinity dir from)
  (define r (flow-row-at f pos affinity))
  (define p (flow-row-piece r))
  (define l (piece-layout p)) (define segs (piece-segs p)) (define start (block-start p))
  (define forward? (eq? (eq? dir 'right) (not (text-layout-rtl? l))))
  (define limit (layout-line-to (text-row-line (row-of-line p (vector-length (block-rows p))))))
  (define x (flow-caret-x f r pos affinity))
  ;; A place of the text beside a hint may be drawn on its other side where directions meet, so a step counts only when
  ;; it is on the way as drawn: further along the row, or on a later one.
  (define left (or from r))
  (define (on-the-way? q s)
    (define r* (flow-row-at f q s))
    (define x* (flow-caret-x f r* q s))
    (cond [(eq? left r*) (if (eq? dir 'right) (> x* (+ x 0.01)) (< x* (- x 0.01)))]
          [(eq? (flow-row-piece left) (flow-row-piece r*)) (eq? forward? (> (flow-row-index r*) (flow-row-index left)))]
          [else (eq? forward? (> (block-start (flow-row-piece r*)) (block-start (flow-row-piece left))))]))
  (define at (text->shown segs start pos affinity))
  ;; not inside something that is one step, nor only past something the text does not hold. Over a character between two runs of the
  ;; other direction the caret comes to the same position, drawn on the character's other side: that is a step.
  (define (good? to side)
    (and (not (for/or ([s (in-list segs)]) (and (not (eq? (seg-kind s) 'text)) (< (seg-shown-from s) to) (< to (seg-shown-to s)))))
         (let-values ([(q s) (shown->text segs start to side)])
           (and (or (not (= q pos)) (= to at)) (on-the-way? q s)))))
  (define-values (at* side*) (text-layout-step l at affinity dir good?))
  (if (or (and (= at at*) (eq? affinity side*)) (and (block-joined? p) (> at* limit)))
      (leave f r pos affinity dir forward?)
      (let-values ([(q s) (shown->text segs start at* side*)])
        ;; past a page break, which takes no room, at once to the row below it
        (if (and forward? (at-break? f q s)) (values q 'after) (values q s)))))
;; Whether a place is at a row's end behind a page break that takes no room (rally #611): the caret is drawn there as before the break, so no step ends
;; there. Where something is shown for the break it is a place like others.
(define (at-break? f pos affinity)
  (and (eq? affinity 'before) (> pos (low-of f)) (pair? (breaks-in f (sub1 pos) pos))
       (let ([r (flow-row-at f pos 'before)]) (< (abs (- (flow-caret-x f r pos 'before) (flow-caret-x f r (sub1 pos) 'after))) 0.01))))
;; Off the end of a piece: into the next or the last one, or over the line break.
(define (leave f r pos affinity dir forward?)
  (define p (flow-row-piece r))
  (cond
    [forward?
     (cond [(not (block-next p)) (values pos affinity)]
           [(and (block-joined? p) (not (= pos (block-next p)))) (values (block-next p) 'after)]
           [(block-joined? p) (if (eq? affinity 'before) (move f pos 'after dir #:from r) (values pos affinity))]
           [else (values (block-next p) 'after)])]
    [(= (block-start p) (low-of f)) (values pos affinity)]
    [(char=? (rope-char-ref (text-flow-text f) (sub1 (block-start p))) #\newline) (values (line-end-of f (sub1 (block-start p))) 'before)]
    [(eq? affinity 'after) (move f pos 'before dir #:from r)]
    [else (values pos affinity)]))

;; -> the table that has pos, the cell it is in, or #f where no caret can stand, and that cell's flow
(define (cell-around f pos)
  (define l (table-over f pos))
  (define t (and l (table-layout-table l)))
  (define cell (and t (text-table-cell-at t pos)))
  (define on? (and cell (<= (text-table-cell-from cell) pos (text-table-cell-to cell))))
  (values t (and on? cell) (and on? (cell-layout-flow (lay-cell l cell)))))
(define (flow-for f pos) (let-values ([(_t _cell own) (cell-around f pos)]) (or own f)))
(define (flow-cell-range f pos)
  (define t (flow-table-at f pos))
  (define cell (and t (text-table-cell-at t pos)))
  (and cell (cons (text-table-cell-from cell) (text-table-cell-to cell))))
;; The last place in the table where a caret can stand
(define (last-place t) (text-table-cell-to (last (cells-of t))))
(define (cells-of t) (append-map text-table-row-cells (text-table-rows t)))
(define (flow-stop f pos dir)
  (define t (flow-table-at f pos))
  (define cell (and t (text-table-cell-at t pos)))
  (cond
    [(and (not t) (> pos 0) (= pos (rope-length (text-flow-text f))) (flow-table-at f (sub1 pos)))
     => (lambda (last-one) (if (nothing-after? f last-one) (last-place last-one) pos))]
    [(or (not t) (and cell (<= (text-table-cell-from cell) pos (text-table-cell-to cell)))) pos]
    [(eq? dir 'forward) (or (for/first ([c (in-list (cells-of t))] #:when (> (text-table-cell-from c) pos)) (text-table-cell-from c))
                            (if (nothing-after? f t) (last-place t) (text-table-to t)))]
    [else (or (for/last ([c (in-list (cells-of t))] #:when (< (text-table-cell-to c) pos)) (text-table-cell-to c))
              (text-table-from t))]))
;; Out of a cell: into the next one or the one before it, or out of the table; #f at the text's start, and at its end where nothing shows after the table.
(define (cross f t cell dir)
  (define cells (cells-of t))
  (cond
    [(eq? dir 'forward) (define next (cdr (memq cell cells))) (cond [(pair? next) (text-table-cell-from (car next))] [(nothing-after? f t) #f] [else (text-table-to t)])]
    [(for/last ([c (in-list cells)] #:break (eq? c cell)) c) => text-table-cell-to]
    [(= (text-table-from t) 0) #f]
    [else (flow-stop f (line-end-of f (sub1 (text-table-from t))) 'back)]))

(define (flow-step f pos dir)
  (define-values (t cell own) (cell-around f pos))
  (cond
    [(not t) (flow-stop f (step f pos dir) dir)]
    [(not cell) (flow-stop f pos dir)]
    [else (define q (step own pos dir)) (if (= q pos) (or (cross f t cell dir) pos) q)]))
(define (flow-move f pos affinity dir)
  (define-values (t cell own) (cell-around f pos))
  (cond
    [(not t)
     (define-values (p side) (move f pos affinity dir))
     (define stop (flow-stop f p (if (> p pos) 'forward 'back)))
     (values stop (if (= stop p) side (if (> p pos) 'after 'before)))]
    [else
;; from cell to cell as the columns go, whichever way a cell's own text is read
     (define forward? (eq? (eq? dir 'right) (not (table-layout-mirror (table-over f pos)))))
     (define way (if forward? 'forward 'back))
     (define (out q) (if q (values q (if forward? 'after 'before)) (values pos affinity)))
     (cond
       [(not cell) (out (flow-stop f pos way))]
       [else
        (define-values (p side) (move own pos affinity dir))
        (if (and (= p pos) (eq? side affinity)) (out (cross f t cell way)) (values p side))])]))
