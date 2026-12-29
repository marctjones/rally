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
         "rope.rkt" "properties.rkt" "document-changes.rkt" "breaks.rkt" "paragraphs.rkt" "tables.rkt" "table-look.rkt" "lists.rkt" "styled-text.rkt")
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
;; heading-rows: how many stand again on each page. heights: for each row a number, (list 'exactly number) or #f. indent, align: where it is.
(struct table-block (widths rows heading-rows heights indent align))
;; lines: around it, (list top end bottom start), each 'none or (list width color kind), as table-look.rkt has them; or #f where all are the usual ones.
;; margins: in it, (list top end bottom start), or #f for those a table has by itself. place: 'top, 'center or 'bottom.
(struct cell-block (row-span column-span fill lines margins place paragraphs))
;; below?: it is not in the merged cell's first row. right?: nor in its first column. lines: as a cell-block's, #f where the merged cell goes on.
(struct covered-block (below? right? lines))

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
  (define lines? (or (text-table-lines-said? t) (for/or ([r (in-range (text-table-row-count t))]) (text-table-row-lines-said? t r))))
  (table-block
   (text-table-column-widths t)
   (for/list ([r (in-range (text-table-row-count t))])
     (for/list ([c (in-range (text-table-column-count t))])
       (define cell (text-table-cell-ref t r c))
       (define-values (below? right?) (values (< (text-table-cell-row cell) r) (< (text-table-cell-column cell) c)))
       (if (or below? right?)
           (covered-block below? right? (and lines? (for/list ([side (in-list '(top end bottom start))]) (text-table-line t r c side))))
           (cell-block (text-table-cell-row-span cell) (text-table-cell-column-span cell) (hash-ref (text-table-cell-properties cell) 'fill #f)
                       (and lines? (cell-lines t cell)) (text-table-cell-margins t cell) (text-table-cell-place cell) (cell-paragraphs d cell item-at)))))
   (text-table-heading-rows t)
   (for/list ([r (in-range (text-table-row-count t))]) (text-table-row-height t r))
   (text-table-indent t) (text-table-align t)))
;; The widest line along each side of a cell.
(define (cell-lines t cell)
  (define-values (top left) (values (text-table-cell-row cell) (text-table-cell-column cell)))
  (define-values (bottom right) (values (sub1 (row-stop cell)) (sub1 (column-stop cell))))
  (define (widest side places)
    (argmax (lambda (l) (if (pair? l) (car l) 0)) (for/list ([p (in-list places)]) (text-table-line t (car p) (cdr p) side))))
  (define (across r) (for/list ([c (in-range left (add1 right))]) (cons r c)))
  (define (down c) (for/list ([r (in-range top (add1 bottom))]) (cons r c)))
  (list (widest 'top (across top)) (widest 'end (down right)) (widest 'bottom (across bottom)) (widest 'start (down left))))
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
;; look: a hash with what is known of 'fill, 'vertical-align, of each of cell-line-keys, and of 'margins, a list as 'cell-margins has. width: or #f.
(struct cell-text (text rows columns look width))

;; rows: a list of lists of cell-text. A cell goes to the first place in its row that no cell above covers. widths: of the first
;; columns, each a number or #f, where they are known apart from the cells'. heading-rows: how many of the first rows stand again on each page.
;; heights: of the first rows, each as 'row-height has it or #f. more: what else the table's break says, a list of (key . value).
(define (cells->table rows [widths '()] #:heading-rows [heading-rows 0] #:heights [heights '()] #:more [more '()])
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
       (table-from (for/hash ([p (in-list placed)]) (values (cons (first p) (second p)) (cddr p))) height columns widths heading-rows heights more)))

(define (table-from cells height columns widths heading-rows heights more)
  (define known
    (for/list ([c (in-range columns)] [given (in-sequences widths (in-cycle '(#f)))])
      (or given (for/or ([r (in-range height)])
                  (define p (hash-ref cells (cons r c) #f))
                  (and p (= (third p) 1) (cell-text-width (first p)))))))
  (define-values (lines lines-at) (lines-from cells height columns))
  (define row-heights (for/vector #:length height ([_ (in-range height)] [h (in-sequences heights (in-cycle '(#f)))]) h))
  (define margins (most-common (for*/list ([p (in-hash-values cells)] [m (in-value (hash-ref (cell-text-look (first p)) 'margins #f))] #:when m) m)))
  (styled-text-join
   (append
    (for*/list ([r (in-range height)] [c (in-range (add1 columns))])
      (define p (hash-ref cells (cons r c) #f))
      (cond [(= c columns) (row-line (< r heading-rows) (vector-ref row-heights r))]
            [p (define across (min (third p) (- columns c)))
               (define look (cell-text-look (first p)))
               (define own (hash-ref look 'margins #f))
               (as-cell (cell-text-text (first p)) (second p) across
                        (append (for*/list ([key (in-list '(fill vertical-align))] [value (in-value (hash-ref look key #f))] #:when value) (cons key value))
                                (if (and own (not (equal? own margins))) (list (cons 'cell-margins own)) '())
                                (hash-ref lines-at (cons r c) '())))]
            [else (line "" '(ends . cell))]))
    (list (apply line "" '(ends . table)
                 (append (if (ormap values known) (list (cons 'column-widths known)) '())
                         (if lines (list (cons 'table-lines lines)) '())
                         (if (and margins (not (equal? margins usual-margins))) (list (cons 'cell-margins margins)) '())
                         more))))))
;; The line that ends a row.
(define (row-line heading? height)
  (apply line "" '(ends . row) (append (if heading? '((heading-row . #t)) '()) (if height (list (cons 'row-height height)) '()))))
(define usual-margins '(3 6 3 6))    ; as a view has them

;; Other programs say the lines of a table cell by cell. -> what the table says of them, (list outside inside), or #f when it is as any other;
;; and what cells say where theirs are others: (row . column) -> a list of (key . line). Of two cells that say something of the line between them the
;; wider holds, so a cell says its own too where the one beside it differs.
(define (lines-from cells height columns)
  (define said? (for*/or ([p (in-hash-values cells)] [key (in-list cell-line-keys)]) (and (hash-ref (cell-text-look (first p)) key #f) #t)))
  (define owner (make-hash))      ; a place -> where the cell seen there starts
  (define (stop at) (let ([p (hash-ref cells at)]) (values (min height (+ (car at) (second p))) (min columns (+ (cdr at) (third p))))))
  (for ([at (in-hash-keys cells)])
    (define-values (down across) (stop at))
    (for* ([r (in-range (car at) down)] [c (in-range (cdr at) across)]) (hash-set! owner (cons r c) at)))
  (define (raw at key) (hash-ref (cell-text-look (first (hash-ref cells at))) key 'none))
  ;; the cells at the other side of a cell's side, and what that side is to them
  (define (beside at key)
    (define-values (down across) (stop at))
    (define places
      (case key
        [(cell-top) (for/list ([c (in-range (cdr at) across)]) (cons (sub1 (car at)) c))]
        [(cell-bottom) (for/list ([c (in-range (cdr at) across)]) (cons down c))]
        [(cell-start) (for/list ([r (in-range (car at) down)]) (cons r (sub1 (cdr at))))]
        [else (for/list ([r (in-range (car at) down)]) (cons r across))]))
    (remove-duplicates (for*/list ([p (in-list places)] [o (in-value (hash-ref owner p #f))] #:when o) o)))
  (define (facing key) (case key [(cell-top) 'cell-bottom] [(cell-bottom) 'cell-top] [(cell-start) 'cell-end] [else 'cell-start]))
  ;; where only two cells meet at a line, both have the one that holds
  (define (settled at key)
    (define others (beside at key))
    (if (and (= (length others) 1) (equal? (beside (car others) (facing key)) (list at)))
        (let ([a (raw at key)] [b (raw (car others) (facing key))]) (if (line-holds? a b) a b))
        (raw at key)))
  (cond
    [(not said?) (values #f (hash))]
    [else
     (define all (for*/hash ([at (in-hash-keys cells)] [key (in-list cell-line-keys)]) (values (cons at key) (settled at key))))
     (define-values (inner outer)
       (for*/fold ([inner '()] [outer '()]) ([(at+key v) (in-hash all)])
         (if (null? (beside (car at+key) (cdr at+key))) (values inner (cons v outer)) (values (cons v inner) outer))))
     (define outside (most-common outer))
     (define inside (if (null? inner) outside (most-common inner)))
     (define usual? (for/and ([v (in-hash-values all)]) (and (real? v) (<= v 1))))
     (define others
       (for*/fold ([h (hash)]) ([(at+key v) (in-hash all)])
         (define-values (at key) (values (car at+key) (cdr at+key)))
         (define here (beside at key))
         (if (and (equal? v (if (null? here) outside inside)) (for/and ([o (in-list here)]) (equal? v (hash-ref all (cons o (facing key))))))
             h
             (hash-update h at (lambda (l) (cons (cons key v) l)) '()))))
     (if usual? (values #f (hash)) (values (list outside inside) others))]))
;; The value that l has most often, of those the one that is least when written; #f for an empty list.
(define (most-common l)
  (define counts (for/fold ([h (hash)]) ([v (in-list l)]) (hash-update h v add1 0)))
  (for/fold ([best #f] [n 0] #:result best) ([v (in-list (sort (hash-keys counts) string<? #:key (lambda (v) (format "~s" v)) #:cache-keys? #t))])
    (if (> (hash-ref counts v) n) (values v (hash-ref counts v)) (values best n))))
;; more: what else its break says, a list of (key . value)
(define (as-cell st down across more)
  (define s (styled-text-string st))
  (define end (sub1 (string-length s)))
  (define (at i key value) (list i (add1 i) key value))
  (styled-text s
               (append (filter (lambda (r) (not (table-key? r))) (styled-text-properties st))
                       (for/list ([ch (in-string s)] [i (in-naturals)] #:when (char=? ch #\newline)) (at i 'ends (if (= i end) 'cell 'cell-paragraph)))
                       (if (> down 1) (list (at end 'row-span down)) '())
                       (if (> across 1) (list (at end 'column-span across)) '())
                       (for/list ([key+value (in-list more)]) (at end (car key+value) (cdr key+value))))))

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
                   [else (row-line (hash-ref (text-table-row-properties (table-row t r)) 'heading-row #f) (text-table-row-height t r))]))
           (list (apply line "" '(ends . table)
                        (append (if (ormap values widths) (list (cons 'column-widths widths)) '())
                                (for*/list ([key (in-list '(table-lines cell-margins))] [value (in-value (hash-ref (text-table-properties t) key #f))] #:when value) (cons key value))))))))))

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
     (define (cell st) (cell-text (styled-text-join (list st (styled-text "\n" '()))) 1 1 (hash) #f))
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
