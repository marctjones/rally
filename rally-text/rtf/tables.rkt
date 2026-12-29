#lang racket/base
;; Rows that were read, each with the edges of its cells, as the rows and columns of a table.
(require racket/list "../styled-text.rkt" "../text-runs.rkt" "../table-text.rkt"
         "units.rkt")
(provide (struct-out edge) (struct-out row-text) rows->cells)

;; ---- a table --------------------------------------------------------------------------------------------------------

;; What a row says of a cell. right: its right edge in twips. below?, beside?: the cell above, or before it, goes on here. look: a hash, as
;; table-text.rkt's cell-text has it.
(struct edge (right below? beside? look))
;; A row that was read. cells: their styled texts. edges: as many or more. heading?: it stands again on each page. said: a hash of what else is said
;; of it: 'height, in pixels, below 0 for exactly that; 'left, where its first cell starts, in twips; 'align, the table's.
(struct row-text (cells edges heading? said))
(define near 30)    ; twips between two edges that are taken for one

;; Rows, first to last, as rows of cell-text, and the widths of the columns.
(define (rows->cells rows)
  (define table-left (if (pair? rows) (hash-ref (row-text-said (car rows)) 'left 0) 0))
  ;; for each row its cells as (vector text right edge), a cell for each edge, and those that go on beside made one with the one before
  (define placed
    (for/list ([row (in-list rows)])
      (define n (max (length (row-text-cells row)) (length (row-text-edges row))))
      (define-values (cells _right)
        (for/fold ([cells '()] [right table-left])
                  ([text (in-sequences (row-text-cells row) (in-cycle (list empty-cell)))] [e (in-sequences (row-text-edges row) (in-cycle '(#f)))]
                   [_ (in-range n)])
          (define to (if e (max (add1 right) (edge-right e)) (+ right 1500)))
          (values (if (and e (edge-beside? e) (pair? cells) (empty-cell? text))
                      (cons (vector (vector-ref (car cells) 0) to (with-side (vector-ref (car cells) 2) 'cell-end e)) (cdr cells))
                      (cons (vector text to e) cells))
                  to)))
      (reverse cells)))
  ;; the edges of all rows, near ones as one, each with its column
  (define all (remove-duplicates (sort (for*/list ([row (in-list placed)] [cell (in-list row)]) (vector-ref cell 1)) <)))
  (define stops
    (reverse (for/fold ([stops '()]) ([x (in-list all)]) (if (and (pair? stops) (< (- x (car stops)) near)) stops (cons x stops)))))
  (define column-of     ; an edge -> the column after it
    (for/fold ([table (hasheqv)] [rest stops] [k 0] #:result table) ([x (in-list all)])
      (define next? (and (pair? rest) (>= x (car rest))))
      (define k* (if next? (add1 k) k))
      (values (hash-set table x k*) (if next? (cdr rest) rest) k*)))
  ;; each row as (vector text column span edge). One with a cell of no width between two near edges has a column for each.
  (define spread
    (for/list ([row (in-list placed)])
      (define ends (for/list ([cell (in-list row)]) (hash-ref column-of (vector-ref cell 1))))
      (define apart? (for/and ([a (in-list (cons 0 ends))] [b (in-list ends)]) (< a b)))
      (for/list ([cell (in-list row)] [from (in-list (cons 0 ends))] [to (in-list ends)] [i (in-naturals)])
        (if apart?
            (vector (vector-ref cell 0) from (- to from) (vector-ref cell 2))
            (vector (vector-ref cell 0) i 1 (vector-ref cell 2))))))
  (define (place cell) (cons (vector-ref cell 1) (vector-ref cell 2)))
  (define (goes-on? cell) (and (vector-ref cell 3) (edge-below? (vector-ref cell 3)) (empty-cell? (vector-ref cell 0))))
  ;; from the last row up. under: how many cells that go on stand under each other from a place in the row below on, and the edge of the last
  (define upwards (reverse spread))
  (define-values (cells _under)
    (for/fold ([out '()] [under (hash)]) ([row (in-list upwards)] [above (in-list (append (cdr upwards) '(())))])
      (define places (for/hash ([cell (in-list above)]) (values (place cell) #t)))
      (define (below cell) (hash-ref under (place cell) '(0 . #f)))
      (values (cons (for/list ([cell (in-list row)] #:unless (and (goes-on? cell) (hash-ref places (place cell) #f)))
                      (define e (with-side (vector-ref cell 3) 'cell-bottom (cdr (below cell))))
                      (cell-text (vector-ref cell 0) (add1 (car (below cell))) (vector-ref cell 2) (if e (edge-look e) (hasheq)) #f))
                    out)
              (for/hash ([cell (in-list row)] #:when (goes-on? cell)) (values (place cell) (cons (add1 (car (below cell))) (or (cdr (below cell)) (vector-ref cell 3))))))))
  (values cells
          (if (ormap (lambda (row) (pair? (row-text-edges row))) rows)
              (for/list ([a (in-list (cons table-left stops))] [b (in-list stops)]) (length-value (/ (- b a) twips)))
              '())))
;; e with what e2, of the last cell that goes on from it, says of one side
(define (with-side e key e2)
  (define line (and e e2 (hash-ref (edge-look e2) key #f)))
  (if line (struct-copy edge e [look (hash-set (edge-look e) key line)]) e))
(define empty-cell (styled-text "\n" '()))
(define (empty-cell? st) (string=? (styled-text-string st) "\n"))
