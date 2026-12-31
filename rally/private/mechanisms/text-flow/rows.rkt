#lang racket/base
;; The rows of a flow one by one, and what a row of letters answers: its measures, the caret's place in it, and what a click hits.
(require racket/list "../../base/geom.rkt" "../../drawing/text-layout.rkt" "flow.rkt" "shown.rkt" "pieces.rkt")
(provide flow-line? flow-row-space-before flow-row-space-after flow-row-room-above flow-row-box-below flow-row-clear-top flow-row-beside? flow-row-line-height row-shift
         flow-row-first? flow-row-last? flow-row-baseline flow-row-rtl? flow-row-look row-of-line flow-row-at flow-top-row flow-row-after
         flow-row-before flow-row-width flow-row-left flow-caret-x flow-hit flow-spans shown-spans (struct-out flow-shown) flow-row-shown
         flow-row-boxed? flow-row-prefix flow-row-prefix-bounds)

;; ---- what a row is ----------------------------------------------------------------------------------

(define flow-line? text-row?)
(define flow-row-space-before text-row-space-before)
(define flow-row-space-after text-row-space-after)
;; What of the space before is left out at the top of a page; and how far below its letters' line the paragraph's box ends, or something beside the text for which the row keeps room
(define (flow-row-room-above r) (- (flow-row-space-before r) (text-row-pad-above r) (if (text-row-held? r) (text-row-cleared r) 0)))
(define (flow-row-box-below r) (+ (text-row-pad-below r) (text-row-cleared-below r)))
;; How far below the row's top the line would start if nothing stood beside it, from where a box of its paragraph counts
(define (flow-row-clear-top r) (- (flow-row-space-before r) (text-row-cleared r)))
;; Whether something stands beside a row that belongs to a row above it
(define (flow-row-beside? r)
  (define p (flow-row-piece r)) (define i (flow-row-index r))
  (define those (if (= i 0) (piece-reached p) (piece-taken p)))
  (and (pair? those)
       (let ([top (+ (for/sum ([q (in-vector (block-rows p) 0 i)]) (text-row-full-height q)) (flow-row-space-before r))])
         (for/or ([t (in-list those)]) (> (taken-bottom t) top)))))
(define (flow-row-line-height r) (- (text-row-full-height r) (flow-row-space-before r) (flow-row-space-after r)))
;; where the layout's left edge is for this row: whatever turns a place of the layout into one of the row adds it
(define (row-shift r) (+ (piece-shift (flow-row-piece r)) (text-row-aligned r)))
(define (flow-row-first? r) (and (piece-first? (flow-row-piece r)) (= 0 (flow-row-index r))))
(define (flow-row-last? r)
  (define p (flow-row-piece r))
  (and (not (block-joined? p)) (= (flow-row-index r) (sub1 (vector-length (block-rows p))))))
;; how far below the row's top its letters stand
(define (flow-row-baseline r)
  (define ln (text-row-line r))
  (+ (text-row-above r) (- (layout-line-baseline ln) (layout-line-top ln))))
(define (flow-row-rtl? r) (text-layout-rtl? (piece-layout (flow-row-piece r))))
(define (flow-row-look r) (piece-look (flow-row-piece r)))

;; ---- from row to row --------------------------------------------------------------------------------

(define (row-of-line p i) (vector-ref (block-rows p) (max 0 (min i (sub1 (vector-length (block-rows p)))))))

(define (flow-row-at f pos0 [affinity 'after])
  (define pos (max (low-of f) (min pos0 (high-of f))))
  (define p
    (let loop ([p (piece-at f (walk-start f pos))])
      (define next (block-next p))
      (if (and next (or (> pos next) (and (= pos next) (or (eq? affinity 'after) (not (block-joined? p))))))
          (loop (piece-at f next))
          p)))
  (define rows (block-rows p))
  (or (for/last ([r (in-vector rows)] #:when (if (or (eq? affinity 'after) (table-row? r)) (<= (flow-row-start r) pos) (< (flow-row-start r) pos))) r)
      (vector-ref rows 0)))

;; The first of the rows that start at pos's row's start: what a view that starts there shows first. A row of nothing
;; but hints starts where the next one does.
(define (flow-top-row f pos)
  (let loop ([r (flow-row-at f pos)])
    (define b (flow-row-before f r))
    (if (and b (= (flow-row-start b) (flow-row-start r))) (loop b) r)))

(define (flow-row-after f r)
  (define p (flow-row-piece r)) (define i (add1 (flow-row-index r)))
  (cond [(< i (vector-length (block-rows p))) (vector-ref (block-rows p) i)]
        [(block-next p) => (lambda (n) (vector-ref (block-rows (piece-at f n)) 0))]
        [else #f]))
(define (flow-row-before f r)
  (define p (flow-row-piece r)) (define i (sub1 (flow-row-index r)))
  (define start (block-start p))
  (cond
    [(>= i 0) (vector-ref (block-rows p) i)]
    [(= start (low-of f)) #f]
    [else
     (define first (walk-start f (sub1 start)))
     (let loop ([q (piece-at f first)])
       (if (and (block-next q) (< (block-next q) start)) (loop (piece-at f (block-next q))) (row-of-line q (vector-length (block-rows q)))))]))

;; ---- a row of letters -------------------------------------------------------------------------------

;; Where a row's letters end on the right, and where they start on the left; for a row of none, where its caret is.
(define (flow-row-width r)
  (define spans (letter-spans r))
  (max 0 (if (null? spans) (row-origin r) (let ([s (last spans)]) (+ (car s) (cdr s))))))
(define (flow-row-left r)
  (define spans (letter-spans r))
  (if (null? spans) (row-origin r) (caar spans)))
(define (letter-spans r)
  (define ln (text-row-line r))
  (shown-spans (flow-row-piece r) r (layout-line-from ln) (layout-line-to ln)))
(define (row-origin r) (+ (row-shift r) (layout-line-x (text-row-line r))))

;; The caret's x on row r. A position another row shows is taken to the nearer end of this one.
(define (flow-caret-x f r pos [affinity 'after])
  (define p (flow-row-piece r))
  (define ln (text-row-line r))
  (define at (max (flow-row-start r) (min pos (flow-row-end r))))
  (define (place side)   ; as shown: hidden text at a row's edge is shown at the edge, not on the next row
    (max (layout-line-from ln) (min (layout-line-to ln) (text->shown (piece-segs p) (block-start p) at side))))
  (define first? (= (flow-row-index r) 0)) (define last? (= (add1 (flow-row-index r)) (vector-length (block-rows p))))
  (define wanted (cond [(and (= at (flow-row-start r)) (not first?)) 'after]
                       [(and (= at (flow-row-end r)) (not last?)) 'before]
                       [else affinity]))
  (define shown (place wanted))
  (define side (cond [(and (= shown (layout-line-from ln)) (not first?)) 'after]
                     [(and (= shown (layout-line-to ln)) (not last?)) 'before]
                     [else wanted]))
  (+ (row-shift r) (rect-x (text-layout-caret (piece-layout p) shown side))))

(define (flow-hit f r x)
  (define p (flow-row-piece r)) (define ln (text-row-line r))
  (define-values (at side) (text-layout-hit (piece-layout p) (- x (row-shift r)) (+ (layout-line-top ln) 0.5)))
  (define-values (pos s) (shown->text (piece-segs p) (block-start p) at side))
  (define (on-row q) (max (flow-row-start r) (min q (flow-row-end r))))
  ;; On something the text does not hold, or beside it, the nearest of the places around, as drawn: where directions
  ;; meet, that need not be the next one in the text.
  (define beside-other?
    (for/or ([sg (in-list (piece-segs p))])
      (and (memq (seg-kind sg) '(virtual replaced)) (<= (seg-shown-from sg) at (seg-shown-to sg)))))
  (define near 100)
  (cond
    [beside-other?
     (define best
       (argmin (lambda (c) (abs (- x (flow-caret-x f r (car c) (cdr c)))))
               (cons (cons (on-row pos) s)
                     (for*/list ([q (in-range (on-row (- pos near)) (add1 (on-row (+ pos near))))] [side (in-list '(after before))])
                       (cons q side)))))
     (values (car best) (cdr best))]
    [else (values (on-row pos) s)]))

;; What part of a row the characters in [from, to) cover: a list of (cons x width).
(define (flow-spans f r from to)
  (define p (flow-row-piece r))
  (define a (max from (flow-row-start r))) (define b (min to (flow-row-end r)))
  (if (< a b)
      (shown-spans p r (text->shown (piece-segs p) (block-start p) a 'after) (text->shown (piece-segs p) (block-start p) b 'before))
      '()))
(define (shown-spans p r a b)
  (define ln (text-row-line r))
  (define a* (max a (layout-line-from ln))) (define b* (min b (layout-line-to ln)))
  (if (< a* b*)
      (for/list ([s (in-list (text-layout-selection (piece-layout p) a* b*))] #:when (= (rect-y s) (layout-line-top ln)))
        (cons (+ (row-shift r) (rect-x s)) (rect-w s)))
      '()))

;; What row r shows that is not in the text, in its order: a string, an image or an element, the range of the text it
;; stands for (from = to when it stands for none), and where it is, from the row's left end and top. A string that goes on
;; in the next row is told of once, in the row where it starts.
(struct flow-shown (content from to bounds) #:transparent)
(define (flow-row-shown r)
  (define p (flow-row-piece r)) (define ln (text-row-line r))
  (for/list ([s (in-list (piece-spots p))] #:when (and (<= (layout-line-from ln) (spot-at s)) (< (spot-at s) (layout-line-to ln))))
    (define spans (shown-spans p r (spot-at s) (spot-end s)))
    (define x (if (null? spans) 0 (apply min (map car spans))))
    (define right (if (null? spans) 0 (apply max (map (lambda (sp) (+ (car sp) (cdr sp))) spans))))
    (flow-shown (spot-content s) (spot-from s) (spot-to s)
                (if (spot-box? s)
                    (rect x (- (flow-row-baseline r) (spot-ascent s)) (spot-width s) (spot-height s))
                    (rect x (flow-row-space-before r) (- right x) (flow-row-line-height r))))))

;; What of its paragraph's box is behind a row at x, y: the background and the borders. It goes under everything that is drawn of any row.
(define (flow-row-boxed? r) (and (piece-box (flow-row-piece r)) #t))

;; What stands before a row, its line's prefix where it is a string, or #f; and where that is, from the row's left end and top.
(define (flow-row-prefix r)
  (define p (flow-row-piece r))
  (define prefix (if (flow-row-first? r) (piece-prefix p) (piece-wrap-prefix p)))
  (and (string? prefix) (not (string=? prefix "")) prefix))
(define (flow-row-prefix-bounds f r)
  (define p (flow-row-piece r))
  (define w (prefix-width f (or (flow-row-prefix r) "") (piece-prefix-style p)))
  (define x (+ (piece-prefix-x p) (text-row-aligned r)))
  (rect (if (and (flow-row-rtl? r) (text-flow-width f)) (- x w) x) (flow-row-space-before r) w (flow-row-line-height r)))
