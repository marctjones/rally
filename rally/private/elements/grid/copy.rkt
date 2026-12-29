#lang racket/base
;; A grid's rows as text, those out of view too (tree/row-texts.rkt; rally #466), and copying what is selected (rally #409).
(require racket/string racket/lazy-require "../../tree/element.rkt" "../../tree/row-texts.rkt" "../../mechanisms/grid-source.rkt" "../copy-rows.rkt" "table.rkt" "merges.rkt"
         "selection.rkt")
(lazy-require ["html.rkt" (cells->html)])
(module compiled-too racket/base (require (for-label (only-in "html.rkt"))))
(provide row-text texts-of can-copy? copy!)

;; The texts of the cells of row r from left to right. A merged cell is its first one, and the others are empty.
(define (cell-texts el r [left 0] [right (sub1 (ncols el))] #:as [as values])
  (define merges (row-merges el r))
  (define (text c)
    (define m (merge-of merges r c))
    (if (and m (not (and (= r (grid-range-top m)) (= c (grid-range-left m))))) "" (as (grid-view-text-at el r c))))
  (for/list ([c (in-range left (add1 right))]) (text c)))
(define (row-text el r) (string-join (cell-texts el r) "\t"))
;; What spreadsheets write for a cell whose own text has a tab or a line break in it, and read back as one cell.
(define (quoted s) (if (regexp-match? #rx"[\t\r\n]" s) (string-append "\"" (string-replace s "\"" "\"\"") "\"") s))

;; The selected cells of the source: none on the line for a new row.
(define (chosen-range el)
  (define range (grid-view-selected-range el))
  (and range (< (grid-range-bottom range) (data-rows el)) range))
(define (texts-of el which)
  (define range (and (eq? which 'chosen) (chosen-range el)))
  (cond
    [range
     (define top (grid-range-top range))
     (row-texts (add1 (- (grid-range-bottom range) top)) (lambda (i) (list 'row (+ top i)))
                (lambda (i) (cell-texts el (+ top i) (grid-range-left range) (grid-range-right range) #:as quoted)))]
    [else (row-texts (if (eq? which 'all) (data-rows el) 0) (lambda (i) (list 'row i)) (lambda (i) (cell-texts el i)))]))

(define (can-copy? el) (and (property el 'copy) (chosen-range el) #t))
;; Of more cells than this only the text is copied: each is some hundred characters of HTML.
(define html-cells 20000)
(define (copy! el)
  (define (html)
    (define range (chosen-range el))
    (and range (<= (grid-range-count range) html-cells) (cells->html el range)))
  (and (can-copy? el) (copy-chosen! el (lambda () (chosen-range el)) #:html html)))
