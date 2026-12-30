#lang racket/base
;; The blocks of a flow (rally #467). A block is what is laid out at once and can be measured by itself: a piece of a line, or a table's row. Every row is in
;; one. A line longer than a piece is several, joined.
;;   (flow-block-at f pos)      the block that has pos; (flow-block-after f b), the one after it, or #f
;;   (flow-row-in-block f r)    -> where r's block starts, and how far r is below its top
;;   (flow-block-row f start y) -> the row y below the top of the block that starts there, and how far below the row's top
;;   (flow-table-row-at f pos)  what a table's row at pos is apart from its height, laid out or not, or #f when no table shows there
;;   (flow-afresh f)            the same flow with nothing laid out and a cache of its own: what is laid out by it goes with it
;;   (flow-measures-as? f g)    whether a block that says the same is as high in both, but for those where sections are of another width
;;   (flow-widths-otherwise f g c)   where that is, as (cons from to) in the text of g. c: the change set that led from the one's text to the other's
;;   (flow-guess f lines characters)   how high so much text would be, for text that was not laid out
(require "../../base/text-lib.rkt" "../../base/rich-text.rkt" "../../base/geom.rkt" "../../drawing/text-layout.rkt"
         "../../tree/text-decoration.rkt" "flow.rkt" "tables.rkt" "rows.rkt" "cells.rkt" "pieces.rkt" "beside.rkt")
(provide flow-reached flow-floats-otherwise (struct-out flow-block) (struct-out flow-table-row) (struct-out flow-shape) flow-block-at flow-block-after flow-view-size
         flow-row-in-block flow-block-row flow-table-row-at flow-afresh flow-measures-as? flow-widths-otherwise flow-guess)

;; end: where the next block starts, or for the last one the place after the text's end, so that every place is in one. rows, height:
;; of all of it. joined?: the next block goes on from it, and may change with it. shape: of a table's row, what its height goes by besides
;; its text: where the columns are, whether it is the last, whether a merged cell comes from the row above it, and whether one goes on
;; below it. sized: the elements in it, each with the size it was laid out with.
;; boxed?: whether it is in a paragraph's box, or has a space above it that depends on the one before, and so what is drawn and left free above and
;; below it goes by the paragraphs beside it.
;; reached: what reaches into it of what stands beside the text (taken, flow.rkt); it is joined too when some of that goes on below it.
(struct flow-block (start end rows height joined? shape sized boxed? reached))
(struct flow-table-row (start end shape))
(struct flow-shape (columns last? above? below?) #:transparent)

(define (flow-block-at f pos) (row-block f (flow-row-at f (min pos (rope-length (text-flow-text f))))))
(define (flow-block-after f b)
  (and (<= (flow-block-end b) (rope-length (text-flow-text f))) (flow-block-at f (flow-block-end b))))
(define (flow-block-start-of r) (if (table-row? r) (flow-row-start r) (block-start (flow-row-piece r))))
(define (row-block f r)
  (define p (flow-row-piece r))
  (define after (or (block-next p) (add1 (rope-length (text-flow-text f)))))
  (cond
    [(table-row? r)
     (define l (table-row-layout r)) (define i (flow-row-index r))
     (define facts (row-facts l i after))
     (flow-block (flow-row-start r) (flow-table-row-end facts) 1 (row-height l i) (flow-shape-below? (flow-table-row-shape facts)) (flow-table-row-shape facts)
                 (for*/list ([cell (in-list (cells-in r))] #:when (= i (text-table-cell-row cell))
                             [own (in-value (cell-layout-flow (lay-cell l cell)))]
                             [(_start q) (in-hash (text-flow-pieces own))] #:when (piece? q)
                             [sized (in-list (sized-in f q))])
                   sized)
                 #f '())]
    [else
     (flow-block (block-start p) after (vector-length (block-rows p)) (for/sum ([q (in-vector (block-rows p))]) (flow-row-height q))
                 (and (or (block-joined? p) (pair? (piece-leaves p)) (> (text-row-cleared-below (vector-ref (block-rows p) (sub1 (vector-length (block-rows p))))) 0)) #t)
                 #f (sized-in f p) (and (or (piece-box p) (piece-neighbour? p)) #t) (piece-reached p))]))
(define (sized-in f p)
  (for/list ([s (in-list (piece-spots p))] #:when (inline-view? (spot-content s))) (cons (spot-content s) (flow-view-size f (spot-content s)))))
(define (flow-view-size f v) (let-values ([(w h) ((text-flow-view-size f) v)]) (size w h)))
(define (goes-on-below? l i)
  (define t (table-layout-table l))
  (for/or ([c (in-range (text-table-column-count t))]) (> (cell-stop (text-table-cell-ref t i c)) (add1 i))))

(define (flow-row-in-block f r)
  (values (flow-block-start-of r)
          (if (table-row? r) 0 (for/sum ([q (in-vector (block-rows (flow-row-piece r)) 0 (flow-row-index r))]) (flow-row-height q)))))
(define (flow-block-row f start y)
  (define r (flow-row-at f start))
  (cond
    [(table-row? r) (values r (min y (flow-row-height r)))]
    [else
     (define rows (block-rows (flow-row-piece r)))
     (let loop ([i 0] [y y])
       (define q (vector-ref rows i))
       (cond [(and (>= y (flow-row-height q)) (< (add1 i) (vector-length rows))) (loop (add1 i) (- y (flow-row-height q)))]
             [else (values q (min y (flow-row-height q)))]))]))
(define (flow-table-row-at f pos)
  (define l (table-over f pos))
  (and l (row-facts l (or (for/last ([r (in-vector (table-rows l))] [i (in-naturals)] #:when (<= (flow-row-start r) pos)) i) 0) (table-to l))))
;; after: where the block after the table starts
(define (row-facts l i after)
  (define rows (table-rows l))
  (define last? (= (add1 i) (vector-length rows)))
  (flow-table-row (flow-row-start (vector-ref rows i)) (if last? after (flow-row-start (vector-ref rows (add1 i))))
                  (flow-shape (table-layout-edges l) last? (and (> i 0) (goes-on-below? l (sub1 i))) (goes-on-below? l i))))

(define (flow-afresh f)
  (define own (make-flow-cache (flow-cache-reading (text-flow-cache f))))   ; one reading for all of them: what one reads, no other reads again (rally #529)
  (struct-copy text-flow f [cache own] [carry #f] [pieces (make-hasheqv)] [starts (make-hasheqv)] [ranges (make-hash)] [line (box #f)] [tables (box '())] [floats (floats-afresh (text-flow-floats f))]))
(define (flow-measures-as? f g)
  (and (or (not (text-flow-floats f)) (not (text-flow-floats g)) (equal? (floats-key (text-flow-floats f)) (floats-key (text-flow-floats g))))
       (eq? (text-flow-theme f) (text-flow-theme g)) (equal? (text-flow-font f) (text-flow-font g))
       (widths-alike? (text-flow-width f) (text-flow-width g)) (= (text-flow-spacing f) (text-flow-spacing g)) (= (text-flow-zoom f) (text-flow-zoom g)) (eq? (text-flow-larger-space? f) (text-flow-larger-space? g)) (eq? (text-flow-line-after-table? f) (text-flow-line-after-table? g))))
(define (widths-alike? a b) (or (equal? a b) (and a b (or (vector? a) (vector? b)))))
(define (flow-widths-otherwise f g c)
  (define-values (a b) (values (text-flow-width f) (text-flow-width g)))
  (define (spans w) (if (vector? w) (vector->list w) (list (cons 0 w))))
  (cond
    [(or (equal? a b) (not (or (vector? a) (vector? b)))) '()]
    [else
     (define end (rope-length (text-flow-text g)))
     (define past (add1 end))
     (define before (for/list ([s (in-list (spans a))]) (cons (if (= (car s) 0) 0 (changes-map-pos c (car s) #:side 'after)) (cdr s))))
     ;; down both, from start to start
     (let loop ([at 0] [before before] [after (spans b)])
       (define (next l) (if (pair? (cdr l)) (car (cadr l)) past))
       (define to (min (next before) (next after)))
       (define (on l) (if (<= (next l) to) (cdr l) l))
       (define rest (if (>= to past) '() (loop to (on before) (on after))))
       (if (or (equal? (cdar before) (cdar after)) (>= at to)) rest (cons (cons at (min end (max at (sub1 to)))) rest)))]))
(define (flow-reached f start) (if (text-flow-floats f) (taken-into f start piece-at walk-start) '()))
;; Where in the text of g a paragraph has something beside it that takes room and did not in f's, or the other way round
(define (flow-floats-otherwise f g c)
  (define-values (before after) (values (floats-room-at (text-flow-floats f)) (floats-room-at (text-flow-floats g))))
  (cond
    [(and (null? before) (null? after)) '()]
    [else
     (define moved (for/list ([b (in-list before)]) (cons (changes-map-pos c (car b) #:side 'before) (cdr b))))
     (define-values (was is) (values (for/hash ([b (in-list moved)]) (values b #t)) (for/hash ([a (in-list after)]) (values a #t))))
     (append (for/list ([b (in-list moved)] #:unless (hash-ref is b #f)) (cons (car b) (car b)))
             (for/list ([a (in-list after)] #:unless (hash-ref was a #f)) (cons (car a) (car a))))]))
(define (flow-guess f lines characters)
  (define line (layout-line-height (text-flow-base f)))
  (define width (flow-width-at f 0))
  (define across (and width (/ width (max 1 (text-layout-width (lay-plain f "0" #f))))))
  (* (ceiling (* line (text-flow-spacing f))) (+ lines (if across (/ characters (max 1 across)) 0))))
