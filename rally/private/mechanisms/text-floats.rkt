#lang racket/base
;; What stands beside a text at places of its own, over it or under it (layer 2; docs/DESIGN.md section 11, C2b; rally #537): what of it a text has, and where each is among the rows that are placed.
;;
;;   (floats-in text properties say size column)   the text's, in its order, as a flow takes them (text-flow.rkt)
;;       say      a name -> a floating (tree/floating.rkt) or #f, for each value of the character property 'floating
;;       size     an inline-view -> how wide and how high it is
;;       column   a position -> how wide the text is there, how far its left edge is from the paper's, and how wide that is; without paper 0 and the text's own width
;;   (floats-standing p left [page])   those of a placement's flow (placed-text.rkt) that belong to a row of it, as (listof standing), in the text's order. left: where the text's left edge is.
;;                                     page: the sheet that all of it is on, or #f
;;   (struct standing (float bounds))
;;   (struct sheet-place (y high text-y text-high))   where a sheet starts down the surface, how high it is, and the same of its text
(require "../base/contract.rkt" racket/list "../base/text-lib.rkt" "../base/rich-text.rkt" "../base/geom.rkt" "../tree/floating.rkt" "../tree/text-decoration.rkt" "text-flow.rkt" "placed-text.rkt")
(define position/c exact-nonnegative-integer?)
(provide
 (contract-out
  [floats-in (-> rope? property-set? (-> any/c (or/c #f floating?)) (-> inline-view? (values (>=/c 0) (>=/c 0))) (-> position/c (values real? real? real?)) (listof float?))]
  [struct sheet-place ([y real?] [high real?] [text-y real?] [text-high real?])]
  [struct standing ([float float?] [bounds rect?])]
  [floats-standing (->* (placement? real?) ((or/c #f sheet-place?)) (listof standing?))]
  [floats-far (-> text-flow? (values (>=/c 0) (>=/c 0)))]))

(define (floats-in t properties say size column)
  (for*/list ([r (in-list (sort (property-set-of-key properties 'floating) < #:key first))]
              [at (in-value (first r))] #:when (< at (rope-length t))
              [what (in-value (and (third r) (say (third r))))] #:when what)
    (define c (floating-content what))
    (define-values (w h) (if (inline-image? c) (values (inline-image-width c) (inline-image-height c)) (let-values ([(w h) (size c)]) (values (max 1 w) (max 1 h)))))
    (define-values (wide before paper) (column at))
    (define-values (from room) (if (eq? (floating-x-from what) 'page) (values (- before) paper) (values 0 wide)))
    (define x (+ from (case (floating-x what) [(left) 0] [(center) (/ (- room w) 2)] [(right) (- room w)] [else (floating-x what)])))
    (float at (rope-line->offset t (rope-offset->line t at)) (third r) what x (if (memq (floating-y-from what) '(paragraph line)) (floating-y what) 0) w h)))

(struct sheet-place (y high text-y text-high))
(struct standing (float bounds))
;; The place that says where one is: its paragraph's start, or its own.
(define (goes-by a) (if (eq? (floating-y-from (float-what a)) 'paragraph) (float-from a) (float-at a)))
(define (floats-standing p left [page #f])
  (define f (placement-flow p))
  (define fl (text-flow-floats f))
  (define rows (placement-rows p))
  (cond
    [(or (not fl) (null? rows)) '()]
    [else
     (define-values (first-one last-one) (values (flow-row-start (placed-row-row (first rows))) (row-last (placed-row-row (last rows)))))
     (for*/list ([a (in-list (floats-all fl))]
                 [at (in-value (goes-by a))] #:when (<= first-one at last-one)
                 ;; nor where a fold has it: the caret has no place there
                 #:unless (let ([u (flow-hidden-range f at at)]) (and u (< (car u) at (cdr u))))
                 [l (in-value (placement-line-of p (flow-place-at f at 'after)))] #:when (and l (placed-line-in-sight? l)))
       (standing a (rect (across a l left) (down a l page) (float-w a) (float-h a))))]))
(define (row-last r) (if (flow-line? r) (flow-row-end r) (text-table-to (flow-row-table r))))
;; In a table's cell a place across from the text is one from the cell's own.
(define (across a l left)
  (define what (float-what a))
  (define cell (flow-place-cell (placed-line-place l)))
  (define of-row (placed-line-row l))
  (define b (and cell (eq? (floating-x-from what) 'text) (for/first ([c (in-list (flow-row-cells (placed-row-row of-row)))] #:when (eq? (flow-cell-cell c) cell)) (flow-cell-bounds c))))
  (cond
    [b
     (define from (placed-line-x l))
     (define room (- (rect-w b) (* 2 (- from (placed-row-x of-row) (rect-x b)))))
     (+ from (case (floating-x what) [(left) 0] [(center) (/ (- room (float-w a)) 2)] [(right) (- room (float-w a))] [else (floating-x what)]))]
    [else (+ left (float-x a))]))
(define (down a l page)
  (define what (float-what a))
  (define y (floating-y what))
  (define (within top high) (+ top (case y [(top) 0] [(center) (/ (- high (float-h a)) 2)] [(bottom) (- high (float-h a))] [else y])))
  (define line-top (+ (placed-line-y l) (flow-row-clear-top (placed-line-line l))))
  (case (floating-y-from what)
    [(paragraph) (+ line-top y)]
    [(line) (+ (placed-line-top l) y)]
    [(text) (if page (within (sheet-place-text-y page) (sheet-place-text-high page)) line-top)]
    [else (if page (within (sheet-place-y page) (sheet-place-high page)) line-top)]))

;; How far above the row that it goes by one of them starts at the most, and how far below it one ends
(define (floats-far f)
  (define fl (text-flow-floats f))
  (for/fold ([up 0] [down 0]) ([a (in-list (if fl (floats-all fl) '()))]) (values (max up (- (float-y a))) (max down (+ (float-y a) (float-h a))))))
