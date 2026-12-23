#lang racket/base
;; Tables of a rich text (rally #363), read. A table is lines of the text, and the break of each says what it ends
;; (breaks.rkt). This is one of two rows and two columns; the second cell has two paragraphs:
;;
;;   Item       'cell
;;   Cost       'cell-paragraph
;;   in euros   'cell
;;              'row
;;   Tea        'cell
;;   3          'cell
;;              'row
;;              'table
;;
;; Of the table, on its last break: 'column-widths, a list with a number above 0 for each column. Of a cell, on its break:
;; 'column-span and 'row-span, integers from 1, and 'fill, any value that a program gives a meaning. A program's own data
;; may be on any of them.
;;
;; Choices:
;; - A row and the table have a break of their own, an empty line, and the last cell's does not end them too. So putting in
;;   or taking out a row or a column, also the last, never changes what another break says. Two sources can each add a last
;;   column and take theirs back in either order, and the row keeps its end. A program's data on a row's or the table's
;;   break stays there whichever cells and rows come and go.
;; - A merged cell covers cells that are still in the text, empty. Every row so has as many cells as there are columns, and
;;   when a merge is undone no other cell moves to another column. A view passes over the covered ones.
;; - Every sequence of breaks is a table, for undoing one step among others can leave any. A break also ends what is inside
;;   what it ends: text before a row's break that no cell's break ended is a cell. A row that is short has empty cells,
;;   which have no break. A span covers only empty cells that no other covers, and only inside the table: it is cut to
;;   that, so no text is ever hidden. A table without rows has one, with one cell.
;; - Reading looks at the table and a little around it, in steps that double, and not at the whole text.
(require racket/list "rope.rkt" "document-changes.rkt" "breaks.rkt")
(provide text-table? text-table-from text-table-to text-table-rows text-table-column-count text-table-column-widths
         text-table-break text-table-properties
         text-table-row? text-table-row-index text-table-row-from text-table-row-to text-table-row-cells
         text-table-row-break text-table-row-properties
         text-table-cell? text-table-cell-row text-table-cell-column text-table-cell-row-span text-table-cell-column-span
         text-table-cell-from text-table-cell-to text-table-cell-break text-table-cell-properties
         text-table-at text-table-cell-at text-table-cell-ref text-table-cells-between
         ;; for table-changes.rkt
         table-range row-end table-end table-row-count table-row table-slot row-stop column-stop cells-rectangle)

;; from, to: with every break of it. break: where the table's own break is, #f when it is gone. end: where a row is put
;; after the last. rows: the rows, a vector. slots: for each row a vector with a cell for every column, also the covered
;; ones. shown: the same with the cell that is seen there.
(struct text-table (from to break end properties column-count row-vector slots shown))
;; cells: those that are seen and start in the row. end: where a cell is put after its last.
(struct text-table-row (index from to break end properties cells) #:transparent)
;; from, to: its text, without its break. break: where that is, #f for a cell that is not in the text.
(struct text-table-cell (row column row-span column-span from to break properties) #:transparent)
(define row-end text-table-row-end)
(define table-end text-table-end)

(define (text-table-rows t) (vector->list (text-table-row-vector t)))
(define (table-row-count t) (vector-length (text-table-row-vector t)))
(define (table-row t r) (vector-ref (text-table-row-vector t) r))
(define (table-slot t r c) (vector-ref (vector-ref (text-table-slots t) r) c))

;; ---- where a table is -------------------------------------------------------------------------------

(define first-step 4096)     ; characters looked through at first, then twice as many

;; Where the table that pos is in starts and ends, as a pair, or #f when it is in none. Its last break is in it.
(define (table-range d pos)
  (define b (break-after d pos))
  (and b (break-kind (line-break-properties b)) (cons (table-start d (line-start d pos)) (table-stop d (line-break-pos b)))))

;; at: the start of a line of the table
(define (table-start d at)
  (let loop ([to at] [step first-step])
    (define from (max 0 (- to step)))
    (define before
      (for/last ([b (in-list (breaks-in d from to))] #:when (memq (break-kind (line-break-properties b)) '(#f table))) b))
    (cond [before (add1 (line-break-pos before))] [(= from 0) 0] [else (loop from (* 2 step))])))

;; at: a break of the table
(define (table-stop d at)
  (define length (rope-length (document-text d)))
  (let loop ([from at] [step first-step] [end (add1 at)])
    (define to (min length (+ from step)))
    ;; end: after the last break known to be of the table
    (define-values (end* over?)
      (for/fold ([end end] [over? #f]) ([b (in-list (breaks-in d from to))] #:break over?)
        (case (break-kind (line-break-properties b))
          [(#f) (values end #t)]
          [(table) (values (add1 (line-break-pos b)) #t)]
          [else (values (add1 (line-break-pos b)) #f)])))
    (if (or over? (= to length)) end* (loop to (* 2 step) end*))))

;; ---- reading it ---------------------------------------------------------------------------------------

;; The table that pos is in, or #f. The place after its last break is not in it.
(define (text-table-at d pos)
  (define range (table-range d pos))
  (and range (read-table d (car range) (cdr range))))

;; What a row has before the number of columns is known: cells, a list of (list from to break properties).
(struct raw-row (from to break end properties cells))

(define (read-table d from to)
  ;; the row that is open, with the cells it has, newest first, closed by the break b or where the table ends
  (define (close-row row-from cells cell-from end b)
    (define all (if (< cell-from end) (cons (list cell-from end #f (hash)) cells) cells))
    (raw-row row-from (if b (add1 (line-break-pos b)) end) (and b (line-break-pos b)) end (if b (line-break-properties b) (hash)) (reverse all)))
  (define-values (rows table-break row-from cells cell-from)
    (for/fold ([rows '()] [table-break #f] [row-from from] [cells '()] [cell-from from]) ([b (in-list (breaks-in d from to))])
      (define next (add1 (line-break-pos b)))
      (define end (line-break-end b))
      (case (break-kind (line-break-properties b))
        [(cell) (values rows #f row-from (cons (list cell-from end (line-break-pos b) (line-break-properties b)) cells) next)]
        [(row) (values (cons (close-row row-from cells cell-from end b) rows) #f next '() next)]
        [(table) (values (if (or (< row-from end) (null? rows)) (cons (close-row row-from cells cell-from end #f) rows) rows) b next '() next)]
        [else (values rows #f row-from cells cell-from)])))
  ;; without the table's break, the last row may be open still
  (define all-rows (reverse (if (< row-from to) (cons (close-row row-from cells cell-from to #f) rows) rows)))
  (define columns (apply max 1 (map (lambda (r) (length (raw-row-cells r))) all-rows)))
  (define slots
    (for/vector ([r (in-list all-rows)] [i (in-naturals)])
      (define end (raw-row-end r))
      (for/vector #:length columns ([c (in-sequences (raw-row-cells r) (in-cycle (list (list end end #f (hash)))))] [j (in-range columns)])
        (text-table-cell i j 1 1 (first c) (second c) (third c) (fourth c)))))
  (define shown (cover-cells slots columns))
  (define rows*
    (for/vector ([r (in-list all-rows)] [i (in-naturals)])
      (define cells
        (for/list ([cell (in-vector (vector-ref shown i))] [j (in-naturals)]
                   #:when (and (= (text-table-cell-row cell) i) (= (text-table-cell-column cell) j)))
          cell))
      (text-table-row i (raw-row-from r) (raw-row-to r) (raw-row-break r) (raw-row-end r) (raw-row-properties r) cells)))
  (text-table from to (and table-break (line-break-pos table-break)) (if table-break (line-break-end table-break) to)
              (if table-break (line-break-properties table-break) (hash)) columns rows* slots shown))

;; Which cell is seen in each place, with the spans it has there.
(define (cover-cells slots columns)
  (define rows (vector-length slots))
  (define shown (for/vector #:length rows ([_ (in-range rows)]) (make-vector columns #f)))
  (define (slot r c) (vector-ref (vector-ref slots r) c))
  (define (free? r c) (and (not (vector-ref (vector-ref shown r) c)) (= (text-table-cell-from (slot r c)) (text-table-cell-to (slot r c)))))
  (for* ([r (in-range rows)] [c (in-range columns)] #:unless (vector-ref (vector-ref shown r) c))
    (define cell (slot r c))
    (define (wanted key room)
      (define n (hash-ref (text-table-cell-properties cell) key 1))
      (if (exact-positive-integer? n) (min n room) 1))
    (define width
      (let ([most (wanted 'column-span (- columns c))])
        (let loop ([n 1]) (if (and (< n most) (free? r (+ c n))) (loop (add1 n)) n))))
    (define height
      (let ([most (wanted 'row-span (- rows r))])
        (let loop ([n 1])
          (if (and (< n most) (for/and ([j (in-range c (+ c width))]) (free? (+ r n) j))) (loop (add1 n)) n))))
    (define seen (struct-copy text-table-cell cell [row-span height] [column-span width]))
    (for* ([i (in-range r (+ r height))] [j (in-range c (+ c width))]) (vector-set! (vector-ref shown i) j seen)))
  shown)

;; The widths, one for each column, #f where none is known.
(define (text-table-column-widths t)
  (define widths (hash-ref (text-table-properties t) 'column-widths '()))
  (for/list ([w (in-sequences (if (list? widths) widths '()) (in-cycle '(#f)))] [_ (in-range (text-table-column-count t))])
    (and (rational? w) (> w 0) w)))

;; The cell seen in a row and a column, counted from 0: a merged one in each place that it covers.
(define (text-table-cell-ref t row column)
  (unless (and (exact-nonnegative-integer? row) (< row (table-row-count t))) (raise-argument-error 'text-table-cell-ref "a row of the table" row))
  (unless (and (exact-nonnegative-integer? column) (< column (text-table-column-count t)))
    (raise-argument-error 'text-table-cell-ref "a column of the table" column))
  (vector-ref (vector-ref (text-table-shown t) row) column))

;; The cell that the place pos is in, or #f: outside the table, or on the empty line of a row's or the table's break.
(define (text-table-cell-at t pos)
  (define row
    (for/first ([r (in-vector (text-table-row-vector t))]
                #:when (and (<= (text-table-row-from r) pos)
                            ;; a row without a break of its own ends where its last cell does
                            (if (text-table-row-break r) (< pos (text-table-row-to r)) (<= pos (text-table-row-to r)))))
      (text-table-row-index r)))
  (define column
    (and row
         (for/first ([cell (in-vector (vector-ref (text-table-slots t) row))]
                     #:when (<= (text-table-cell-from cell) pos (or (text-table-cell-break cell) (text-table-cell-to cell))))
           (text-table-cell-column cell))))
  (and column (text-table-cell-ref t row column)))

;; The row and the column after a cell's last.
(define (row-stop cell) (+ (text-table-cell-row cell) (text-table-cell-row-span cell)))
(define (column-stop cell) (+ (text-table-cell-column cell) (text-table-cell-column-span cell)))
;; The rectangle with the cells a and b as corners, widened until no merged cell reaches out of it: its first row and
;; column, and the row and column after its last.
(define (cells-rectangle t a b)
  (let grow ([top (min (text-table-cell-row a) (text-table-cell-row b))] [left (min (text-table-cell-column a) (text-table-cell-column b))]
             [bottom (max (row-stop a) (row-stop b))] [right (max (column-stop a) (column-stop b))])
    (define inside (for*/list ([r (in-range top bottom)] [c (in-range left right)]) (text-table-cell-ref t r c)))
    (define-values (top* left* bottom* right*)
      (values (apply min (map text-table-cell-row inside)) (apply min (map text-table-cell-column inside))
              (apply max (map row-stop inside)) (apply max (map column-stop inside))))
    (if (equal? (list top left bottom right) (list top* left* bottom* right*))
        (values top left bottom right)
        (grow top* left* bottom* right*))))
;; The cells that are seen in that rectangle, in the text's order.
(define (text-table-cells-between t a b)
  (define-values (top left bottom right) (cells-rectangle t a b))
  (for*/list ([r (in-range top bottom)] [c (in-list (text-table-row-cells (table-row t r)))]
              #:when (<= left (text-table-cell-column c) (sub1 right)))
    c))
