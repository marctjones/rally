#lang racket/base
;; Tables and paragraphs of a rich text as they are copied, pasted and converted (rally #363): what html.rkt and rtf.rkt share,
;; and what a view puts on the clipboard and takes from it. A stretch of rich text is a styled-text whose line breaks
;; have the properties of breaks.rkt.
;;
;;   (styled-text-blocks st)     for a writer: its paragraphs and tables, in order
;;   (cells->table rows widths)  from a reader: rows of cells, placed as HTML places them; #f for a table that is too large
;;   (styled-text->string st)    the plain text of st: each row of a table is one line, with a tab between the cells
;;   (rich-text-slice d from to) a part of a rich text. What is inside one cell comes without the cell
;;   (table-cells-text d from to)   the cells between two places in a table, as a table
;;   (text->table text rows)     what is pasted as a table, or #f when it is none
;;   (fit-styled-text d pos st)  st as it can go in at pos: in a cell without tables, elsewhere with its tables on lines of their own
;;   (styled-text-table? st)     whether there is something of a table in st
;;
;; Choices:
;; - What comes from another program is counted before it is made: a table has at most `cell-limit` places and
;;   `column-limit` columns, and a span reaches no further than the rows and columns that some cell starts in. A reader
;;   that is told a table is too large (#f) reads all of its input again with tables as lines with tabs.
;; - In plain text a line break or a tab inside a cell is a space, so that a row is always one line. Spreadsheets put such
;;   a cell in quotes, which every other program would show.
(require racket/list racket/string
         "rope.rkt" "properties.rkt" "document-changes.rkt" "breaks.rkt" "paragraphs.rkt" "tables.rkt" "lists.rkt" "styled-text.rkt")
(provide (struct-out cell-text) cells->table cell-limit column-limit
         (struct-out paragraph-block) (struct-out table-block) (struct-out cell-block) (struct-out covered-block) styled-text-blocks from-right?
         styled-text->string styled-text-document rich-text-slice table-cells-text text->table fit-styled-text styled-text-table?)

(define cell-limit 10000)
(define column-limit 1000)

(define (styled-text-document st)
  (document (string->rope (styled-text-string st)) (property-set-paste empty-property-set 0 (styled-text-properties st))))
(define (table-key? r) (memq (third r) table-keys))
;; Whether some break in it is a table's.
(define (styled-text-table? st)
  (for/or ([r (in-list (styled-text-properties st))]) (and (eq? (third r) 'ends) (memq (fourth r) '(cell-paragraph cell row table)) #t)))
(define (line s . properties) (styled-text (string-append s "\n") (for/list ([p (in-list properties)]) (list (string-length s) (add1 (string-length s)) (car p) (cdr p)))))

;; ---- for a writer ------------------------------------------------------------------------------------------

;; runs: as a line of styled-text-lines. attributes: a hash, empty for the last paragraph when it has no break. item: the list-item it is, or #f.
(struct paragraph-block (runs attributes item))
;; rows: a list of lists, each with a cell-block or a covered-block for every column. widths: a number or #f for each column.
(struct table-block (widths rows))
(struct cell-block (row-span column-span fill paragraphs))
;; below?: it is not in the merged cell's first row. right?: nor in its first column.
(struct covered-block (below? right?))

(define (styled-text-blocks st)
  (define d (styled-text-document st))
  (blocks-of st d (lambda (at) (hash-ref (list-items d) at #f))))
;; d: st as a document. item-at: a break's place in it -> its list-item, or #f
(define (blocks-of st d item-at)
  (define size (string-length (styled-text-string st)))
  (define breaks (breaks-in d 0 size))
  (let loop ([lines (styled-text-lines st)] [breaks breaks] [at 0] [after-table? #f] [blocks '()])
    (cond
      [(null? lines) (reverse blocks)]
      ;; the line after a table's last break is there when something is on it
      [(and after-table? (null? breaks) (null? (car lines))) (reverse blocks)]
      [(null? breaks) (loop '() '() at #f (cons (paragraph-block (car lines) (hash) #f) blocks))]
      [(break-kind (line-break-properties (car breaks)))
       (define t (text-table-at d at))
       (define end (text-table-to t))
       (define n (for/sum ([b (in-list breaks)] #:break (>= (line-break-pos b) end)) 1))
       ;; without a break at its end, the last line is the table's too
       (define open? (and (= end size) (not (char=? (string-ref (styled-text-string st) (sub1 size)) #\newline))))
       (loop (if open? '() (drop lines n)) (drop breaks n) end #t (cons (block-of d t item-at) blocks))]
      [else
       (loop (cdr lines) (cdr breaks) (add1 (line-break-pos (car breaks))) #f
             (cons (paragraph-block (car lines) (attributes-of (line-break-properties (car breaks))) (item-at (line-break-pos (car breaks)))) blocks))])))
(define (attributes-of properties) (for/hash ([(key value) (in-hash properties)] #:when (paragraph-attribute? key value)) (values key value)))

(define (block-of d t item-at)
  (table-block
   (text-table-column-widths t)
   (for/list ([r (in-range (table-row-count t))])
     (for/list ([c (in-range (text-table-column-count t))])
       (define cell (text-table-cell-ref t r c))
       (define-values (below? right?) (values (< (text-table-cell-row cell) r) (< (text-table-cell-column cell) c)))
       (if (or below? right?)
           (covered-block below? right?)
           (cell-block (text-table-cell-row-span cell) (text-table-cell-column-span cell) (hash-ref (text-table-cell-properties cell) 'fill #f)
                       (cell-paragraphs d cell item-at)))))))
(define (cell-paragraphs d cell item-at)
  (define st (slice d (text-table-cell-from cell) (text-table-cell-to cell) #:cells? #f))
  (define blocks (blocks-of st (styled-text-document st) (lambda (at) (item-at (+ at (text-table-cell-from cell))))))
  (append (drop-right blocks 1)
          (list (paragraph-block (paragraph-block-runs (last blocks)) (attributes-of (text-table-cell-properties cell)) (item-at (text-table-cell-to cell))))))

(define (slice d from to #:cells? cells?)
  (define properties (property-set-slice (document-properties d) from to))
  (styled-text (rope-ref-string (document-text d) from to) (if cells? properties (filter (lambda (r) (not (table-key? r))) properties))))

;; Whether the first letter in a table-block is read from the right, which is how a view tells where its first column goes.
(define (from-right? block)
  (for*/or ([row (in-list (table-block-rows block))] [cell (in-list row)] #:when (cell-block? cell)
            [paragraph (in-list (cell-block-paragraphs cell))] [run (in-list (paragraph-block-runs paragraph))]
            [m (in-value (regexp-match #px"\\p{L}" (car run)))] #:when m)
    #:final #t
    (regexp-match? #px"[\u0590-\u08ff\ufb1d-\ufdff\ufe70-\ufefe]" (car m))))

;; ---- from a reader --------------------------------------------------------------------------------------------

;; text: a styled text in which every paragraph, the last too, ends with a line break. rows, columns: what it covers, from 1.
;; fill, width: or #f.
(struct cell-text (text rows columns fill width))

;; rows: a list of lists of cell-text. A cell goes to the first place in its row that no cell above covers. widths: of the first
;; columns, each a number or #f, where they are known apart from the cells'.
(define (cells->table rows [widths '()])
  (define height (length rows))
  (define placed     ; (list row column cell row-span column-span), the last one first, or #f
    (let/ec return
      (define busy (make-hasheqv))        ; a column -> the row that it is free from
      (define-values (all _area)
        (for*/fold ([placed '()] [area 0]) ([(row r) (in-indexed rows)])
          (define-values (placed* area* _c)
            (for/fold ([placed placed] [area area] [from 0]) ([cell (in-list row)])
              (define (free? c) (<= (hash-ref busy c 0) r))
              (define c (let find ([c from]) (cond [(>= c column-limit) (return #f)] [(free? c) c] [else (find (add1 c))])))
              (define down (min (cell-text-rows cell) (- height r)))
              (define across (let widen ([n 1]) (if (and (< n (cell-text-columns cell)) (< (+ c n) column-limit) (free? (+ c n))) (widen (add1 n)) n)))
              (define area* (+ area (* down across)))
              (when (> area* cell-limit) (return #f))
              (for ([i (in-range across)]) (hash-set! busy (+ c i) (+ r down)))
              (values (cons (list r c cell down across) placed) area* (+ c across))))
          (values placed* area*)))
      all))
  (define columns (if (pair? placed) (add1 (apply max (map second placed))) 0))
  (and placed (> columns 0) (<= (* height columns) cell-limit)
       (table-from (for/hash ([p (in-list placed)]) (values (cons (first p) (second p)) (cddr p))) height columns widths)))

(define (table-from cells height columns widths)
  (define known
    (for/list ([c (in-range columns)] [given (in-sequences widths (in-cycle '(#f)))])
      (or given (for/or ([r (in-range height)])
                  (define p (hash-ref cells (cons r c) #f))
                  (and p (= (third p) 1) (cell-text-width (first p)))))))
  (styled-text-join
   (append
    (for*/list ([r (in-range height)] [c (in-range (add1 columns))])
      (define p (hash-ref cells (cons r c) #f))
      (cond [(= c columns) (line "" '(ends . row))]
            [p (define across (min (third p) (- columns c)))
               (as-cell (cell-text-text (first p)) (second p) across (cell-text-fill (first p)))]
            [else (line "" '(ends . cell))]))
    (list (if (ormap values known) (line "" '(ends . table) (cons 'column-widths known)) (line "" '(ends . table)))))))
(define (as-cell st down across fill)
  (define s (styled-text-string st))
  (define end (sub1 (string-length s)))
  (define (at i key value) (list i (add1 i) key value))
  (styled-text s
               (append (filter (lambda (r) (not (table-key? r))) (styled-text-properties st))
                       (for/list ([ch (in-string s)] [i (in-naturals)] #:when (char=? ch #\newline)) (at i 'ends (if (= i end) 'cell 'cell-paragraph)))
                       (if (> down 1) (list (at end 'row-span down)) '())
                       (if (> across 1) (list (at end 'column-span across)) '())
                       (if fill (list (at end 'fill fill)) '()))))

(define (without-last st)
  (define end (sub1 (string-length (styled-text-string st))))
  (styled-text (substring (styled-text-string st) 0 end)
               (for/list ([r (in-list (styled-text-properties st))] #:when (< (first r) end)) (list* (first r) (min end (second r)) (cddr r)))))

;; ---- the clipboard ---------------------------------------------------------------------------------------------

(define (styled-text->string st)
  (define (words runs) (string-append* (map car runs)))
  (if (styled-text-table? st)
      (string-join
       (for/list ([b (in-list (styled-text-blocks st))])
         (if (table-block? b)
             (string-join (for/list ([row (in-list (table-block-rows b))])
                            (string-join (for/list ([c (in-list row)])
                                           (if (cell-block? c)
                                               (regexp-replace* #rx"[\t\r\n]" (string-join (map (lambda (p) (words (paragraph-block-runs p))) (cell-block-paragraphs c)) " ") " ")
                                               ""))
                                         "\t"))
                          "\n")
             (words (paragraph-block-runs b))))
       "\n")
      (styled-text-string st)))

(define (rich-text-slice d from to)
  (define t (text-table-at d from))
  (define cell (and t (text-table-cell-at t from)))
  (slice d from to #:cells? (not (and cell (<= to (text-table-cell-to cell))))))

;; With all of a merged cell that is among them. #f when the two places are not in cells of one table.
(define (table-cells-text d from to)
  (define t (text-table-at d from))
  (define-values (a b) (values (and t (text-table-cell-at t from)) (and t (text-table-cell-at t to))))
  (and a b
       (let-values ([(top left bottom right) (cells-rectangle t a b)])
         (define widths (take (drop (text-table-column-widths t) left) (- right left)))
         (styled-text-join
          (append
           (for*/list ([r (in-range top bottom)] [c (in-range left (add1 right))])
             (define cell (and (< c right) (table-slot t r c)))
             (define at (and cell (text-table-cell-break cell)))
             (cond [at (slice d (text-table-cell-from cell) (add1 at) #:cells? #t)]
                   [cell (styled-text-join (list (slice d (text-table-cell-from cell) (text-table-cell-to cell) #:cells? #t) (line "" '(ends . cell))))]
                   [else (line "" '(ends . row))]))
           (list (if (ormap values widths) (line "" '(ends . table) (cons 'column-widths widths)) (line "" '(ends . table)))))))))

;; text: a string or a styled text. rows: how many rows are selected. A styled text that is one table is that table. Of a plain one, lines
;; with tabs in them are rows, and so are as many lines as there are rows to fill. One cell alone is no table, but text.
(define (text->table text rows)
  (define s (if (string? text) text (styled-text-string text)))
  (cond
    [(and (styled-text? text) (styled-text-table? text))
     (define t (text-table-at (styled-text-document text) 0))
     (and t (= (text-table-to t) (string-length s)) (text-table-break t)
          (> (* (table-row-count t) (text-table-column-count t)) 1)
          text)]
    [else
     (define all (styled-text-split (if (string? text) (styled-text s '()) text)))
     (define lines (if (and (pair? (cdr all)) (string=? (styled-text-string (last all)) "")) (drop-right all 1) all))
     (define (cell st) (cell-text (styled-text-join (list st (styled-text "\n" '()))) 1 1 #f #f))
     (cond
       [(string-contains? s "\t")
        (cells->table (for/list ([l (in-list lines)])
                        (for/list ([words (in-list (string-split (styled-text-string l) "\t" #:trim? #f))]) (cell (styled-text words '())))))]
       [(and (> rows 1) (= (length lines) rows)) (cells->table (for/list ([l (in-list lines)]) (list (cell l))))]
       [else #f])]))

(define (fit-styled-text d pos st)
  (cond
    [(not (styled-text-table? st)) st]
    [(text-table-at d pos) (without-tables st)]
    [(and (> pos (line-start d pos)) (table-first? st)) (styled-text-join (list (styled-text "\n" '()) st))]
    [else st]))
(define (table-first? st) (and (text-table-at (styled-text-document st) 0) #t))
;; A paragraph for each of a cell; the empty lines that end a row and the table go.
(define (without-tables st)
  (define d (styled-text-document st))
  (define n (string-length (styled-text-string st)))
  (define-values (pieces at last-kind)
    (for/fold ([pieces '()] [at 0] [last-kind #f]) ([b (in-list (breaks-in d 0 n))])
      (define kind (break-kind (line-break-properties b)))
      (define next (add1 (line-break-pos b)))
      (values (if (and (memq kind '(row table)) (= at (line-break-end b))) pieces (cons (slice d at next #:cells? #f) pieces)) next kind)))
  (define all (styled-text-join (reverse (if (< at n) (cons (slice d at n #:cells? #f) pieces) pieces))))
  (if (and last-kind (= at n) (pair? pieces)) (without-last all) all))
