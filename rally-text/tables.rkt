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
;; - A row is kept with its places counted from its own start, and the table with where each row starts, so that a table is taken over
;;   from one text to the next (tables-follow, rally #439): typing in a cell reads that row again, and for the others only where they
;;   start is another. What a program asks for is made of the two, a row at a time, when it is asked for.
(require racket/list "rope.rkt" "changes.rkt" "properties.rkt" "document-changes.rkt" "breaks.rkt")
(provide text-table? text-table-from text-table-to text-table-rows text-table-column-count text-table-column-widths
         text-table-break text-table-properties
         text-table-row? text-table-row-index text-table-row-from text-table-row-to text-table-row-cells
         text-table-row-break text-table-row-properties
         text-table-cell? text-table-cell-row text-table-cell-column text-table-cell-row-span text-table-cell-column-span
         text-table-cell-from text-table-cell-to text-table-cell-break text-table-cell-properties
         text-table-at text-table-cell-at text-table-cell-ref text-table-cells-between
         ;; for a text's layout
         tables-follow text-table-row-count text-table-row-place
         ;; for table-changes.rkt
         table-range row-end table-end table-row-count table-row table-slot row-stop column-stop cells-rectangle)

;; from, to: with every break of it. break: where the table's own break is, #f when it is gone. end: where a row is put
;; after the last. kept: a kept-row for each row. starts: where each starts. spans?: whether a cell says that it covers others, even
;; if it covers none now. shown: what was asked for of each row, a shown-row, or #f.
(struct text-table (from to break end properties column-count kept starts spans? shown))
;; A row, with places from its start. length: with its break. break: where its own is, or #f. end: where a cell is put after its last.
;; slots: a cell for every column, also a covered one, each as if it covered none. count: how many of them the row has itself.
;; covers: for each column #f, for the cell there as it is, or a cover; or #f when that is so for all of them.
(struct kept-row (length break end properties slots count covers))
;; The cell seen in a place: the row and the column it starts in, and its spans.
(struct cover (row column row-span column-span))
;; The same with its places in the text. shown: for each column the cell that is seen there.
(struct shown-row (row slots shown))
;; cells: those that are seen and start in the row. end: where a cell is put after its last.
(struct text-table-row (index from to break end properties cells) #:transparent)
;; from, to: its text, without its break. break: where that is, #f for a cell that is not in the text.
(struct text-table-cell (row column row-span column-span from to break properties) #:transparent)
(define row-end text-table-row-end)
(define table-end text-table-end)

(define (text-table-rows t) (for/list ([i (in-range (text-table-row-count t))]) (table-row t i)))
(define (text-table-row-count t) (vector-length (text-table-kept t)))
(define table-row-count text-table-row-count)
(define (table-row t r) (shown-row-row (row-shown t r)))
(define (table-slot t r c) (vector-ref (shown-row-slots (row-shown t r)) c))
;; Where row r starts, and its own break, or where it ends without one.
(define (text-table-row-place t r)
  (define start (vector-ref (text-table-starts t) r))
  (define k (vector-ref (text-table-kept t) r))
  (values start (+ start (or (kept-row-break k) (kept-row-length k)))))

(define (row-shown t i)
  (define all (text-table-shown t))
  (or (vector-ref all i)
      (let ([made (show-row t i)]) (vector-set! all i made) made)))
(define (show-row t i)
  (define k (vector-ref (text-table-kept t) i))
  (define start (vector-ref (text-table-starts t) i))
  (define (at place) (and place (+ start place)))
  (define slots
    (for/vector #:length (text-table-column-count t) ([c (in-vector (kept-row-slots k))])
      (struct-copy text-table-cell c [from (at (text-table-cell-from c))] [to (at (text-table-cell-to c))] [break (at (text-table-cell-break c))])))
  (define shown
    (if (kept-row-covers k)
        (for/vector #:length (text-table-column-count t) ([c (in-vector (kept-row-covers k))] [slot (in-vector slots)] [j (in-naturals)])
          (cond [(not c) slot]
                [(not (= (cover-row c) i)) (vector-ref (shown-row-shown (row-shown t (cover-row c))) (cover-column c))]
                [(= (cover-column c) j) (struct-copy text-table-cell slot [row-span (cover-row-span c)] [column-span (cover-column-span c)])]
                [else #f]))
        slots))
  ;; what a cell of this row covers beside it is that cell, one object
  (when (kept-row-covers k)
    (for ([c (in-vector (kept-row-covers k))] [j (in-naturals)] #:unless (vector-ref shown j)) (vector-set! shown j (vector-ref shown (cover-column c)))))
  (define cells
    (for/list ([cell (in-vector shown)] [j (in-naturals)] #:when (and (= (text-table-cell-row cell) i) (= (text-table-cell-column cell) j))) cell))
  (shown-row (text-table-row i start (+ start (kept-row-length k)) (at (kept-row-break k)) (at (kept-row-end k)) (kept-row-properties k) cells) slots shown))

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

;; The rows of from..to, which starts where a row does, and the table's break, or #f.
(define (raw-rows d from to)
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
  (values (reverse (if (< row-from to) (cons (close-row row-from cells cell-from to #f) rows) rows)) table-break))

(define (read-table d from to)
  (define-values (all-rows table-break) (raw-rows d from to))
  (define columns (apply max 1 (map (lambda (r) (length (raw-row-cells r))) all-rows)))
  (define kept (for/vector ([r (in-list all-rows)] [i (in-naturals)]) (keep-row r i columns)))
  (define spans? (for*/or ([k (in-vector kept)] [c (in-vector (kept-row-slots k))]) (says-span? c)))
  (text-table from to (and table-break (line-break-pos table-break)) (if table-break (line-break-end table-break) to)
              (if table-break (line-break-properties table-break) (hash)) columns
              (if spans? (cover-cells kept columns) kept) (for/vector ([r (in-list all-rows)]) (raw-row-from r)) spans? (make-vector (vector-length kept) #f)))

;; raw row i as it is kept, with no cell covering another yet
(define (keep-row r i columns)
  (define start (raw-row-from r))
  (define end (raw-row-end r))
  (define cells (raw-row-cells r))
  (define (at place) (and place (- place start)))
  (define slots
    (for/vector #:length columns ([c (in-sequences cells (in-cycle (list (list end end #f (hash)))))] [j (in-range columns)])
      (text-table-cell i j 1 1 (at (first c)) (at (second c)) (at (third c)) (fourth c))))
  (kept-row (- (raw-row-to r) start) (at (raw-row-break r)) (at end) (raw-row-properties r) slots (length cells) #f))

(define (empty-cell? c) (= (text-table-cell-from c) (text-table-cell-to c)))
(define (span-of c key)
  (define n (hash-ref (text-table-cell-properties c) key 1))
  (if (exact-positive-integer? n) n 1))
(define (says-span? c) (or (> (span-of c 'column-span) 1) (> (span-of c 'row-span) 1)))

;; The rows with which cell is seen in each place, and the spans it has there.
(define (cover-cells kept columns)
  (define rows (vector-length kept))
  (define covers (for/vector #:length rows ([_ (in-range rows)]) (make-vector columns #f)))
  (define (slot r c) (vector-ref (kept-row-slots (vector-ref kept r)) c))
  (define (free? r c) (and (not (vector-ref (vector-ref covers r) c)) (empty-cell? (slot r c))))
  (for* ([r (in-range rows)] [c (in-range columns)] #:unless (vector-ref (vector-ref covers r) c) #:when (says-span? (slot r c)))
    (define cell (slot r c))
    (define width
      (let ([most (min (span-of cell 'column-span) (- columns c))])
        (let loop ([n 1]) (if (and (< n most) (free? r (+ c n))) (loop (add1 n)) n))))
    (define height
      (let ([most (min (span-of cell 'row-span) (- rows r))])
        (let loop ([n 1])
          (if (and (< n most) (for/and ([j (in-range c (+ c width))]) (free? (+ r n) j))) (loop (add1 n)) n))))
    (define seen (cover r c height width))
    (for* ([i (in-range r (+ r height))] [j (in-range c (+ c width))]) (vector-set! (vector-ref covers i) j seen)))
  (for/vector #:length rows ([k (in-vector kept)] [c (in-vector covers)])
    (if (for/or ([v (in-vector c)]) v) (struct-copy kept-row k [covers c]) k)))

;; ---- from one text to the next ------------------------------------------------------------------------

;; tables: those read of the document old, in any order. -> what they are in the document new, without those that have to be read
;; again: the ones whose breaks came, went or say something else. The two are compared by what they share, so where new was
;; made of old by an edit this costs what the edit touched, the row it is in, and a number for each row of a table.
(define (tables-follow tables old new)
  (cond
    [(null? tables) '()]
    [else
     (define-values (from to-old to-new) (edited (document-text old) (document-text new)))
     (define shift (- to-new to-old))
     (define c (changes-single (rope-length (document-text old)) from to-old (rope-ref-string (document-text new) from to-new)))
     (define said (property-set-differences (property-set-map (document-properties old) c) (document-properties new) values))
     (define lines? (or (breaks-between? old from to-old) (breaks-between? new from to-new)))
     (filter values (for/list ([t (in-list tables)]) (follow t new from to-old shift lines? said)))]))

(define (breaks-between? d from to)
  (define text (document-text d))
  (not (= (rope-offset->line text from) (rope-offset->line text to))))
;; Where the two texts differ: from there on, up to one place in a and another in b.
(define (edited a b)
  (define-values (start end) (rope-shared-ends a b))
  (define-values (stop-a stop-b) (values (- (rope-length a) end) (- (rope-length b) end)))
  ;; what they share is told by whole chunks, so the rest is compared
  (define-values (sa sb) (values (rope-ref-string a start stop-a) (rope-ref-string b start stop-b)))
  (define room (min (string-length sa) (string-length sb)))
  (define before (let loop ([i 0]) (if (and (< i room) (char=? (string-ref sa i) (string-ref sb i))) (loop (add1 i)) i)))
  (define after
    (let loop ([i 0])
      (if (and (< i (- room before)) (char=? (string-ref sa (- (string-length sa) i 1)) (string-ref sb (- (string-length sb) i 1)))) (loop (add1 i)) i)))
  (values (+ start before) (- stop-a after) (- stop-b after)))

;; from..to of the old text was replaced, shift longer now; lines?: whether a break came or went with it; said: where in the new text
;; other properties are than before.
(define (follow t d from to shift lines? said)
  (define-values (start stop) (values (text-table-from t) (text-table-to t)))
  (define before? (< to start))
  (define after? (>= from stop))
  (define (moved)
    (if (zero? shift)
        t
        (take-over t shift shift (text-table-kept t) (for/vector #:length (text-table-row-count t) ([s (in-vector (text-table-starts t))]) (+ s shift)))))
  (define next
    (cond
      [(not (text-table-break t)) #f]        ; where it ends is not its own to say
      [after? t]
      [before? (moved)]
      [lines? #f]
      [else (read-row-again t d from to shift)]))
  ;; the break before the table counts: it says that no table ends or goes on there
  (and next
       (let ([first-place (max 0 (sub1 (text-table-from next)))])
         (for/and ([r (in-list said)])
           (define-values (a b) (values (max first-place (car r)) (min (text-table-to next) (cdr r))))
           (or (>= a b) (not (breaks-between? d a b)))))
       next))
;; t with these rows, its start moved by start-shift and what is after its rows by end-shift
(define (take-over t start-shift end-shift kept starts)
  (define (at place) (and place (+ place end-shift)))
  (text-table (+ (text-table-from t) start-shift) (at (text-table-to t)) (at (text-table-break t)) (at (text-table-end t)) (text-table-properties t)
              (text-table-column-count t) kept starts (text-table-spans? t) (make-vector (vector-length kept) #f)))
;; The table with the row that from..to is in read anew, or #f where that is not enough.
(define (read-row-again t d from to shift)
  (define starts (text-table-starts t))
  (define i (row-index-at t from))
  (define k (vector-ref (text-table-kept t) i))
  (define start (vector-ref starts i))
  (cond
    [(not (and (kept-row-break k) (<= to (+ start (kept-row-break k))))) #f]
    [else
     (define-values (raws _break) (raw-rows d start (+ start (kept-row-length k) shift)))
     (define r (and (= 1 (length raws)) (keep-row (car raws) i (text-table-column-count t))))
     (define (empties k) (for/list ([c (in-vector (kept-row-slots k))]) (empty-cell? c)))
     (and r
          (= (kept-row-count r) (kept-row-count k))
          ;; a cell covers empty ones only
          (or (not (text-table-spans? t)) (equal? (empties r) (empties k)))
          (take-over t 0 shift
                     (for/vector #:length (vector-length starts) ([k (in-vector (text-table-kept t))] [j (in-naturals)])
                       (if (= j i) (struct-copy kept-row r [covers (kept-row-covers k)]) k))
                     (for/vector #:length (vector-length starts) ([s (in-vector starts)] [j (in-naturals)]) (if (> j i) (+ s shift) s))))]))
;; The row that pos is in, a place from the table's start on: the last that starts there or before.
(define (row-index-at t pos)
  (define starts (text-table-starts t))
  (let loop ([lo 0] [hi (vector-length starts)])      ; the row at lo starts at pos or before, the one at hi after it
    (define mid (quotient (+ lo hi) 2))
    (cond [(= mid lo) lo] [(<= (vector-ref starts mid) pos) (loop mid hi)] [else (loop lo mid)])))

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
  (vector-ref (shown-row-shown (row-shown t row)) column))

;; The cell that the place pos is in, or #f: outside the table, or on the empty line of a row's or the table's break.
(define (text-table-cell-at t pos)
  (define row
    (and (<= (text-table-from t) pos)
         (let* ([i (row-index-at t pos)] [r (table-row t i)])
           ;; a row without a break of its own ends where its last cell does
           (and (if (text-table-row-break r) (< pos (text-table-row-to r)) (<= pos (text-table-row-to r))) i))))
  (define column
    (and row
         (for/first ([cell (in-vector (shown-row-slots (row-shown t row)))]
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
