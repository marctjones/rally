#lang racket/base
;; The lines around the cells of a table, the margins in them, and the rows that head it (rally #532, #521), read from what its breaks say:
;;
;;   'table-lines     on the table's break: (list outside inside), each a line
;;   'cell-margins    on the table's break: (list top end bottom start), in pixels
;;   'heading-row     on a row's break: #t for the first rows, which stand again on each page that the table goes on to
;;   'cell-top 'cell-end 'cell-bottom 'cell-start     on a cell's break: the line at that side of it. 'start is the side that the first column is on
;;
;; A line is 'none, how wide it is in pixels, or (list width color) with the color a string. What a cell says goes before what the table says; of two
;; cells that both say something of the line between them, the wider one holds. A table that says nothing has the lines and margins of the view.
;;
;; Here a line that was read is #f, or (cons width color) with #f for the color that a view gives to all tables.
(require racket/list "tables.rkt")
(provide table-look-value? line-of cell-line-keys cell-look-keys text-table-lines text-table-margins text-table-line text-table-lines-said?
         text-table-row-lines-said? text-table-heading-rows)

(define cell-line-keys '(cell-top cell-end cell-bottom cell-start))
;; What a cell's break says of the cell alone, which goes where the cell does.
(define cell-look-keys (cons 'fill cell-line-keys))

(define (width? v) (and (rational? v) (> v 0)))
(define (line? v) (or (eq? v 'none) (width? v) (and (list? v) (= (length v) 2) (width? (car v)) (string? (cadr v)))))
(define (table-look-value? key value)
  (case key
    [(table-lines) (and (list? value) (= (length value) 2) (andmap line? value))]
    [(cell-margins) (and (list? value) (= (length value) 4) (andmap (lambda (v) (and (rational? v) (>= v 0))) value))]
    [(heading-row) (eq? value #t)]
    [else (and (memq key cell-line-keys) (line? value))]))
(define (line-of v) (cond [(eq? v 'none) #f] [(pair? v) (cons (car v) (cadr v))] [else (cons v #f)]))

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
     (define (width l) (if l (car l) 0))
     (or (cond [(and a b) (let ([x (line-of a)] [y (line-of b)]) (if (>= (width x) (width y)) x y))]
               [(or a b) => line-of]
               [else (define-values (outside inside) (text-table-lines t)) (if beside inside outside)])
         'none)]))

;; How many rows head the table: those from the first on that say so.
(define (text-table-heading-rows t)
  (for/sum ([i (in-range (text-table-row-count t))])
    #:break (not (said (text-table-row-properties (table-row t i)) 'heading-row))
    1))
