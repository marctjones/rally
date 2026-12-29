#lang racket/base
;; How a table looks (rally #532, #521, #628), read from what its breaks say: the lines around its cells, the margins in them, where words stand in
;; a high one, how high its rows are and which of them head it, and where the table is.
;;
;;   'table-lines     on the table's break: (list outside inside), each a line
;;   'cell-margins    on the table's break, and on a cell's for that one: (list top end bottom start), in pixels
;;   'table-indent    on the table's break: how far in it starts, in pixels; below 0 it starts before the text. One in the
;;                    middle or at the end has none
;;   'table-align     on the table's break: 'center or 'end, for one that is narrower than the text. 'start says nothing else than the indent does
;;   'heading-row     on a row's break: #t for the first rows, which stand again on each page that the table goes on to
;;   'row-height      on a row's break: how high it is at least, in pixels, or (list 'exactly height): then what does not fit is not seen
;;   'vertical-align  on a cell's break: 'top, 'center or 'bottom
;;   'cell-top 'cell-end 'cell-bottom 'cell-start     on a cell's break: the line at that side of it. 'start is the side that the first column is on
;;
;; A line is 'none, how wide it is in pixels, (list width color) with the color a string, or (list width color kind): a kind of line-kinds, and a color
;; or #f. The width of a double one is that of both with what is between them. What a cell says goes before what the table says; of two
;; cells that both say something of the line between them, the wider one holds, and of two as wide the one whose kind stands first in line-kinds. A
;; table that says nothing has the lines and margins of the view.
;;
;; Here a line that was read is #f, or (list width color kind) with #f for the color that a view gives to all tables.
(require racket/list "tables.rkt")
(provide table-look-value? line-of make-line line-holds? cell-line-keys cell-look-keys row-look-keys table-place-keys
         text-table-lines text-table-margins text-table-line text-table-lines-said? text-table-row-lines-said? text-table-heading-rows
         text-table-row-height text-table-cell-margins text-table-cell-place text-table-indent text-table-align)

(define cell-line-keys '(cell-top cell-end cell-bottom cell-start))
;; What a cell's break says of the cell alone, which goes where the cell does. What a row's says of the row, and what the table's says of its place.
(define cell-look-keys (append '(fill vertical-align cell-margins) cell-line-keys))
(define row-look-keys '(heading-row row-height))
(define table-place-keys '(table-indent table-align))
(define line-kinds '(double solid dashed dotted))

(define (width? v) (and (rational? v) (> v 0)))
(define (line? v)
  (or (eq? v 'none) (width? v)
      (and (list? v) (<= 2 (length v) 3) (width? (car v))
           (or (string? (cadr v)) (and (pair? (cddr v)) (not (cadr v))))
           (or (null? (cddr v)) (memq (caddr v) line-kinds))
           #t)))
(define (table-look-value? key value)
  (case key
    [(table-lines) (and (list? value) (= (length value) 2) (andmap line? value))]
    [(cell-margins) (and (list? value) (= (length value) 4) (andmap (lambda (v) (and (rational? v) (>= v 0))) value))]
    [(heading-row) (eq? value #t)]
    [(row-height) (or (width? value) (and (list? value) (= (length value) 2) (eq? (car value) 'exactly) (width? (cadr value))))]
    [(vertical-align) (and (memq value '(top center bottom)) #t)]
    [(table-indent) (rational? value)]
    [(table-align) (and (memq value '(start center end)) #t)]
    [else (and (memq key cell-line-keys) (line? value))]))
(define (line-of v) (cond [(eq? v 'none) #f] [(pair? v) (list (car v) (cadr v) (if (pair? (cddr v)) (caddr v) 'solid))] [else (list v #f 'solid)]))
;; A line as a break says it, in the fewest words.
(define (make-line width color [kind 'solid]) (cond [(not (eq? kind 'solid)) (list width color kind)] [color (list width color)] [else width]))
;; Whether a holds against b, both as a break says them, where two cells say something of the line between them.
(define (line-holds? a b)
  (define-values (x y) (values (line-of a) (line-of b)))
  (cond [(not y) #t] [(not x) #f] [(= (car x) (car y)) (>= (length (memq (caddr x) line-kinds)) (length (memq (caddr y) line-kinds)))] [else (> (car x) (car y))]))

(define (said properties key)
  (define v (hash-ref properties key #f))
  (and v (table-look-value? key v) v))
(define (text-table-lines-said? t) (and (said (text-table-properties t) 'table-lines) #t))
;; -> the line outside, and the one inside
(define (text-table-lines t)
  (define v (or (said (text-table-properties t) 'table-lines) '(1 1)))
  (values (line-of (first v)) (line-of (second v))))
;; The margins, or #f when the table says none.
(define (text-table-margins t) (said (text-table-properties t) 'cell-margins))

;; Whether a cell in row r or in the ones next to it says something of its lines.
(define (text-table-row-lines-said? t r)
  (for*/or ([i (in-range (max 0 (sub1 r)) (min (text-table-row-count t) (+ r 2)))] [c (in-range (text-table-column-count t))])
    (define properties (text-table-cell-properties (text-table-cell-ref t i c)))
    (for/or ([key (in-list cell-line-keys)]) (and (hash-has-key? properties key) #t))))

;; The line at a side of the place (r, c) of the grid, 'top, 'end, 'bottom or 'start: 'none where there is none, and #f where one cell is at both sides.
(define (text-table-line t r c side)
  (define-values (i j mine theirs)
    (case side
      [(top) (values (sub1 r) c 'cell-top 'cell-bottom)]
      [(bottom) (values (add1 r) c 'cell-bottom 'cell-top)]
      [(start) (values r (sub1 c) 'cell-start 'cell-end)]
      [else (values r (add1 c) 'cell-end 'cell-start)]))
  (define cell (text-table-cell-ref t r c))
  (define beside (and (< -1 i (text-table-row-count t)) (< -1 j (text-table-column-count t)) (text-table-cell-ref t i j)))
  (cond
    [(and beside (= (text-table-cell-row beside) (text-table-cell-row cell)) (= (text-table-cell-column beside) (text-table-cell-column cell))) #f]
    [else
     (define a (said (text-table-cell-properties cell) mine))
     (define b (and beside (said (text-table-cell-properties beside) theirs)))
     (or (cond [(and a b) (line-of (if (line-holds? a b) a b))]
               [(or a b) => line-of]
               [else (define-values (outside inside) (text-table-lines t)) (if beside inside outside)])
         'none)]))

;; How many rows head the table: those from the first on that say so.
(define (text-table-heading-rows t)
  (for/sum ([i (in-range (text-table-row-count t))])
    #:break (not (said (text-table-row-properties (table-row t i)) 'heading-row))
    1))

;; How high row i is at least, or (list 'exactly height), or #f.
(define (text-table-row-height t i) (said (text-table-row-properties (table-row t i)) 'row-height))
;; The margins in a cell, or #f when neither it nor its table says any.
(define (text-table-cell-margins t cell) (or (said (text-table-cell-properties cell) 'cell-margins) (text-table-margins t)))
;; Where its words stand when it is higher than they are.
(define (text-table-cell-place cell) (or (said (text-table-cell-properties cell) 'vertical-align) 'top))
(define (text-table-indent t) (if (eq? (text-table-align t) 'start) (or (said (text-table-properties t) 'table-indent) 0) 0))
(define (text-table-align t) (or (said (text-table-properties t) 'table-align) 'start))
