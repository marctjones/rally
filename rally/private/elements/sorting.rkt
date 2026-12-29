#lang racket/base
;; Sorting by a press on a heading, for a list with columns and a grid (rally #219, #678). The application sorts; the element tells the press
;; and shows a mark.
;;   #:sorted  #f or (cons column direction): what the rows are sorted by now, 'ascending or 'descending
;;   #:on-sort (column direction -> any): a press on a heading. The sorted column's asks for the other
;;       direction, another's for 'ascending.
(require "../tree/element.rkt")
(provide sort-by! sorted-mark sorted-states)

(define (sort-by! el column)
  (run-callback! el 'on-sort column (if (eq? (direction-of el column) 'ascending) 'descending 'ascending)))
(define (direction-of el column) (let ([now (property el 'sorted)]) (and now (eqv? (car now) column) (cdr now))))
;; -> an icon's name, or #f: up for ascending
(define (sorted-mark el column) (case (direction-of el column) [(ascending) 'chevron-up] [(descending) 'chevron-down] [else #f]))
(define (sorted-states el column) (case (direction-of el column) [(ascending) '(sorted-ascending)] [(descending) '(sorted-descending)] [else '()]))
