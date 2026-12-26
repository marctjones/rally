#lang racket/base
;; Merged cells (rally #105). A merged range is one cell, its top left one: that is what is selected, edited, drawn and told to a screen
;; reader, wherever in the range the pointer is. The source is asked for those in view, and for the one that a cell is in.
(require "../../mechanisms/grid-source.rkt" "table.rkt")
(provide merges? merges-in merge-of merged row-merges covered? settled-merges)

(define (merges? el) (grid-source-merges? (src el)))
;; During paint, the merges in view, a hash from each row in view to the ranges that have a part of it.
;; merged then does not ask the source again for each cell.
(define settled-merges (make-parameter #f))
;; The merged ranges of the source that touch range, inside the table and of more than one cell. The source may give others too.
(define (merges-in el top left bottom right)
  (define last-r (sub1 (data-rows el))) (define last-c (sub1 (ncols el)))
  (cond
    [(or (not (merges? el)) (> top last-r) (> left last-c) (> top bottom) (> left right)) '()]
    [else
     (for*/list ([m (in-list (grid-source-merges (src el) (grid-range top left (min bottom last-r) (min right last-c))))]
                 #:when (and (<= (grid-range-top m) (min bottom last-r)) (<= top (grid-range-bottom m))
                             (<= (grid-range-left m) (min right last-c)) (<= left (grid-range-right m)))
                 [in (in-value (grid-range (grid-range-top m) (grid-range-left m) (min last-r (grid-range-bottom m)) (min last-c (grid-range-right m))))]
                 #:when (> (grid-range-count in) 1))
       in)]))
(define (merge-of merges r c) (for/first ([m (in-list merges)] #:when (grid-range-contains? m r c)) m))
(define (merged el r c)
  (define shown (settled-merges))
  (merge-of (if (and shown (hash-has-key? shown r))
                (hash-ref shown r)
                (merges-in el r c r c))
            r c))
(define (row-merges el r) (merges-in el r 0 r (max 0 (sub1 (ncols el)))))
;; Whether another cell stands for this one.
(define (covered? el r c) (let ([m (merged el r c)]) (and m (not (and (= r (grid-range-top m)) (= c (grid-range-left m)))))))
