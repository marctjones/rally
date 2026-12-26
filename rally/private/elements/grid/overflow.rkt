#lang racket/base
;; Text that does not wrap may run over empty neighbours (rally #485), when the cell's style says so. The cell stays one
;; cell: selection and editing still use its own box. Overflow stops at a cell with content, at the edge of the frozen
;; columns, and at the table's edge. A neighbour is empty when its text is "" and it is not still loading.
(require "../../mechanisms/grid-source.rkt" "table.rkt" "merges.rkt" "styled.rkt")
(provide overflow? overflow-box)

(define (overflow? el r c)
  (define st (style-at el r c))
  (and st (cell-style-overflow? st) (not (cell-style-wrap? st))
       (not (string=? (grid-view-text-at el r c) ""))))

(define (origin el r c)
  (define m (merged el r c))
  (if m (values (grid-range-top m) (grid-range-left m) m) (values r c #f)))

(define (empty-at? el r c)
  (define-values (r0 c0 m) (origin el r c))
  (and (string=? (grid-view-text-at el r0 c0) "")
       (not (grid-source-loading? (src el) r0 c0))
       (not (new-row? el r0))))

(define (same-columns-part? el c0 c1)
  (define n (frozen-columns el))
  (or (and (< c0 n) (< c1 n)) (and (>= c0 n) (>= c1 n))))

(define (span-left el r c)
  (define-values (_ c0 m) (origin el r c))
  (if m (grid-range-left m) c0))
(define (span-right el r c)
  (define-values (_ c0 m) (origin el r c))
  (if m (grid-range-right m) c0))

(define (next-left el r c)
  (define left (span-left el r c))
  (and (positive? left) (sub1 left)))
(define (next-right el r c)
  (define right (span-right el r c))
  (and (< right (sub1 (ncols el))) (add1 right)))

;; How far the empty run goes from c, in the given direction: the last empty column, or c when none.
(define (run-end el r c next)
  (let loop ([at c] [far c])
    (define n (next el r at))
    (cond
      [(not n) far]
      [(not (same-columns-part? el c n)) far]
      [(empty-at? el r n) (loop n n)]
      [else far])))

(define (overflow-columns el r c)
  (cond
    [(not (overflow? el r c)) (values (span-left el r c) (span-right el r c))]
    [else
     (define align (align-at el r c))
     (define left0 (span-left el r c))
     (define right0 (span-right el r c))
     (case align
       [(end) (values (run-end el r left0 next-left) right0)]
       [(center)
        (values (run-end el r left0 next-left) (run-end el r right0 next-right))]
       [else (values left0 (run-end el r right0 next-right))])]))

;; The box the text is drawn in: the cell's own, grown over empty neighbours.
(define (overflow-box el r c x y cw rh)
  (define-values (left right) (overflow-columns el r c))
  (define left0 (span-left el r c))
  (define right0 (span-right el r c))
  (cond
    [(and (= left left0) (= right right0)) (values x cw)]
    [else
     (define extra-left (for/sum ([i (in-range left left0)]) (col-w el i)))
     (define extra-right (for/sum ([i (in-range (add1 right0) (add1 right))]) (col-w el i)))
     (values (- x extra-left) (+ cw extra-left extra-right))]))
