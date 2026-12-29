#lang racket/base
;; Changes of a rich text that keep its tables whole (rally #363): what an edit may do to a table, and the commands of a
;; table. All of it is functions of a document, its text and properties, with no editor state: rich-text.rkt has the
;; filter and the transactions, which only call these.
;;
;; keep-tables-whole is for every edit that knows nothing of tables: typing, pasting, deleting, a program's replacement. The
;; commands give changes that need no such care, and an undo must not go through it, or it would not give back what was.
;;
;; Choices:
;; - A deletion that has some of a table's breaks leaves the breaks of its cells, its rows and the table where they are, so
;;   those cells are emptied. One that has all of the table takes it out. The break before a table stays too where its
;;   paragraph would run into the first cell, and goes where that paragraph goes as a whole.
;; - A line break put into a cell ends a paragraph of that cell, whatever it said where it came from: without that it would
;;   cut the table in two, and a table pasted into a cell would be a table in a table. Its text stays, a paragraph a cell.
;; - A new line break goes on with what the paragraph's own break says, a program's data too, as Enter does in a word
;;   processor; what the change itself says of it is stronger. The styles of characters (styled-text.rkt) are no part of
;;   that. Of a cell's break only the attributes of a paragraph are copied: a program's data there is the cell's. A break
;;   that comes with a table's or a cell's own meaning takes over nothing.
;; - A page break before a paragraph (rally #436) and the number that a list starts with (rally #435) are said of where the paragraph starts,
;;   though its break at the end holds them (start-keys). So of the paragraphs that one is divided into only the first has them, and
;;   paragraphs that are joined have what the first of them did.
;; - A program's data is never copied to a row, column or cell that a command makes. A break that stays keeps its data. As
;;   a row and the table have breaks of their own, no command makes one break take over from another: a row's data stays
;;   on its break when its last cell goes or a new one comes after it, the table's when its last row does, and what goes
;;   with a row, column or cell is the data on its own breaks. Where the first row of a merged cell is deleted, the cell
;;   goes on in the next one: its text and all that was on its break move to the break of the cell there.
;; - Merging leaves every break where it is. The text of the cells goes into the first, a paragraph or more each, empty ones
;;   nothing, and a paragraph's attributes go with it. A program's data stays on the break of the cell it was on.
;; - A command first makes the table what it reads as (even-out): missing cells and breaks are put in and spans are cut to
;;   what they cover. That is part of its one change.
(require racket/list racket/string
         "rope.rkt" "changes.rkt" "change.rkt" "markers.rkt" "properties.rkt" "document-changes.rkt" "styled-text.rkt" "breaks.rkt" "tables.rkt" "table-look.rkt" (only-in "table-text.rkt" styled-text-document cell-limit))
(provide keep-tables-whole
         table-text insert-table paste-table-cells insert-table-row insert-table-column
         insert-page-break insert-paragraph-above-table delete-table delete-table-row delete-table-column merge-table-cells split-table-cell)

(define span-keys '(column-span row-span))
(define (put from to key value) (pstep from to key value #t))
(define (take-off from to key) (pstep from to key #f #f))
(define (newlines s) (for/list ([ch (in-string s)] [i (in-naturals)] #:when (char=? ch #\newline)) i))
(define (length-of d) (rope-length (document-text d)))

;; What a new break in the paragraph that b ends takes over from b, as (cons key value).
(define (continued b)
  (define properties (line-break-properties b))
  (define kind (break-kind properties))
  (for/list ([(key value) (in-hash properties)]
             #:unless (memq key start-keys)   ; starts-kept sees to those
             #:when (case kind
                      [(row table) #f]
                      [(cell) (memq key paragraph-keys)]
                      [else (not (or (memq key table-keys) (memq key styled-text-keys)))]))
    (cons key value)))
;; The keys of the properties that text put in the place of from..to would be inside of.
(define (inherited d from to)
  (for/list ([r (in-list (property-set-in (document-properties d) from to))] #:when (and (< (first r) from) (> (second r) to))) (third r)))

;; ---- an edit that knows nothing of tables ---------------------------------------------------------------

;; What of the change c of d may be done: two values, the change, c itself when it is all of it, and a change set that
;; takes a place in what c would have given to where it is now. Without merged-cells?, what c puts in has no spans.
(define (keep-tables-whole d c #:merged-cells? [merged-cells? #t])
  (define edits      ; each replacement with the breaks in it that stay
    (for/list ([r (in-list (changes-replacements (document-change-text c)))]) (cons (breaks-to-keep d (first r) (second r) (third r)) r)))
  (define all-gone? (andmap (lambda (e) (null? (car e))) edits))
  (define text (if all-gone? (document-change-text c) (changes (length-of d) (append-map (lambda (e) (apply around (car e) (cdr e))) edits))))
  (define moved
    (let-values ([(specs _)
                  (for/fold ([specs '()] [shift 0]) ([e (in-list edits)])
                    (define-values (from to ins) (apply values (cdr e)))
                    (define after (+ from shift (string-length ins)))
                    (values (if (null? (car e)) specs (cons (list after after (make-string (length (car e)) #\newline)) specs))
                            (+ shift (- (string-length ins) (- to from)))))])
      (changes (changes-new-length (document-change-text c)) specs)))
  (define asked (document-change-properties c))
  (define given
    (for*/list ([s (in-list asked)] #:unless (and (not merged-cells?) (pstep-put? s) (memq (pstep-key s) span-keys))
                [from (in-value (changes-map-pos moved (pstep-from s) #:side 'after))]
                [to (in-value (changes-map-pos moved (pstep-to s) #:side 'before))]
                #:when (< from to))
      (struct-copy pstep s [from from] [to to])))
  ;; what the text that is put in takes over, which `given` may change, and what a cell makes of it, which it may not
  (define-values (before after _shift)
    (for/fold ([before '()] [after '()] [shift 0]) ([e (in-list edits)])
      (define-values (from to ins) (apply values (cdr e)))
      (define start (+ from shift))
      (define-values (taken forced) (if (string=? ins "") (values '() '()) (steps-for d from to ins (car e) start given)))
      (values (append taken before) (append forced after) (+ shift (string-length ins) (length (car e)) (- from to)))))
  (define starts (append* (for/list ([key (in-list start-keys)]) (starts-kept key d edits text))))
  (if (and all-gone? (null? before) (null? after) (null? starts) (= (length given) (length asked)))
      (values c moved)
      (values (document-change text (append before starts given after)) moved)))

;; The steps that keep what key says, one of start-keys, with the start of the paragraph that it was said of, after these edits, which give the text
;; by `text`.
(define (starts-kept key d edits text)
  (define t (document-text d))
  (define (said b) (let ([value (hash-ref (line-break-properties b) key #f)]) (and (paragraph-attribute? key value) value)))
  (define (kind b) (and b (break-kind (line-break-properties b))))
  ;; what is put into a cell is in it: a and b both end a paragraph of the text, or both one of that cell
  (define (alike? a b) (if (kind a) (and (memq (kind a) '(cell-paragraph cell)) (memq (kind b) '(cell-paragraph cell))) (not (kind b))))
  (for/fold ([steps '()] [shift 0] [last-end #f] #:result (reverse steps)) ([e (in-list edits)])
    (define-values (from to ins) (apply values (cdr e)))
    (define more (+ (string-length ins) (length (car e)) (- from to)))
    (define breaks (newlines ins))
    (define-values (line-from line-to) (values (rope-offset->line t from) (rope-offset->line t to)))
    (cond
      [(and (null? breaks) (= line-from line-to)) (values steps (+ shift more) last-end)]
      [else
       (define a (break-after d from)) (define b (if (= line-from line-to) a (break-after d to)))
       (define (at-start? pos line) (= pos (rope-line->offset t line)))
       ;; what is said of the first of the paragraphs that this edit gives, or #f: what was of the one that it began in, if no other edit has
       ;; divided that already, or, where whole paragraphs went, what is of the one that is there now
       (define first-one
         (cond [(and (null? breaks) (at-start? from line-from) (at-start? to line-to)) (and b (said b))]
               [else (and a (not (eqv? last-end (line-break-pos a))) (said a))]))
       (define end (and b (changes-map-pos text (line-break-pos b) #:side 'after)))
       (define (mark at value) (pstep at (add1 at) key value (and value #t)))
       (define end-one (and (null? breaks) first-one))
       (values (cond
                 [(or (pair? (car e)) (not (alike? a b))) steps]
                 [else (append (if (and b (not (equal? (said b) end-one))) (list (mark end end-one)) '())
                               (if (and first-one (pair? breaks)) (list (mark (+ from shift (car breaks)) first-one)) '())
                               steps)])
               (+ shift more) (and b (line-break-pos b)))])))

;; from..to replaced by ins, but for the characters at kept, as replacements.
(define (around kept from to ins)
  (define starts (cons from (map add1 kept)))
  (define ends (append kept (list to)))
  (for/list ([a (in-list starts)] [b (in-list ends)] [i (in-naturals)]) (list a b (if (= i 0) ins ""))))

;; The places, first to last, of the breaks that a replacement of from..to by ins has to leave.
(define (breaks-to-keep d from to ins)
  (define text (document-text d))
  (cond
    [(= (rope-offset->line text from) (rope-offset->line text to)) '()]
    [else
     (define-values (found _range)
       (for/fold ([found '()] [range #f]) ([b (in-list (breaks-in d from to))])
         (define at (line-break-pos b))
         (define kind (break-kind (line-break-properties b)))
         (define here (cond [(not kind) #f] [(and range (< at (cdr range))) range] [else (table-range d at)]))
         (values (if (and (memq kind '(cell row table)) (not (whole? here from to))) (cons at found) found) here)))
     (define kept (reverse found))
     ;; the table that what is left after to is in: does what is left before from run into it?
     (define next (table-range d to))
     (define runs-in?
       (and next (< from (car next)) (<= (car next) to)
            (not (and (pair? kept) (< (car kept) (car next))))
            (not (and (= from (line-start d from)) (or (string=? ins "") (string-suffix? ins "\n"))))))
     (if runs-in? (cons (sub1 (car next)) kept) kept)]))
(define (whole? range from to) (and (<= from (car range)) (<= (cdr range) to)))

;; The steps for ins, which is put at start in the place of from..to: what it takes over, and what the cell it is in
;; makes of it.
(define (steps-for d from to ins kept start given)
  (define end (+ start (string-length ins)))
  (define b (break-after d from))
  (define in-table? (and b (break-kind (line-break-properties b)) #t))
  ;; whether the table goes as a whole; looked for only where a break goes, and not at every key typed in a cell
  (define gone? (and in-table? (>= to (add1 (line-break-pos b))) (whole? (table-range d from) from to)))
  (define in-cell? (and in-table? (not gone?)))
  (define breaks (for/list ([i (in-list (newlines ins))]) (+ start i)))
  (define cleared
    (for/list ([key (in-list (inherited d from (if (pair? kept) (car kept) to)))] #:when (or (memq key table-keys) (memq key paragraph-keys)))
      (take-off start end key)))
  (define of-table     ; the places in what is put in where a break of a table may be
    (if (or in-cell? (null? breaks))
        (hasheqv)
        (for*/hasheqv ([s (in-list given)] #:when (and (eq? (pstep-key s) 'ends) (pstep-put? s))
                       [i (in-range (max start (pstep-from s)) (min end (pstep-to s)))])
          (values i #t))))
  (define copied
    (if (and b (not gone?) (pair? breaks))
        (for*/list ([l (in-value (continued b))] [at (in-list breaks)] #:unless (hash-ref of-table at #f) [p (in-list l)])
          (put at (add1 at) (car p) (cdr p)))
        '()))
  (define forced
    (if in-cell?
        (append (for/list ([key (in-list table-keys)]
                           #:when (for/or ([s (in-list given)]) (and (equal? (pstep-key s) key) (< (pstep-from s) end) (> (pstep-to s) start))))
                  (take-off start end key))
                (for/list ([at (in-list breaks)]) (put at (add1 at) 'ends 'cell-paragraph)))
        '()))
  (values (append cleared copied) forced))

;; ---- building a command's change -------------------------------------------------------------------------

;; from..to replaced by string, which gets steps, in places counted from its start, and nothing of the text around it.
(struct splice (from to string steps))
(define (removal from to) (splice from to "" '()))

;; The change of d that makes the splices, none overlapping another, and sets what marks say, steps in the places of d on
;; characters that stay.
(define (build d splices [marks '()])
  (define in-order (sort splices (lambda (a b) (or (< (splice-from a) (splice-from b)) (and (= (splice-from a) (splice-from b)) (< (splice-to a) (splice-to b)))))))
  (define text (changes (length-of d) (for/list ([s (in-list in-order)]) (list (splice-from s) (splice-to s) (splice-string s)))))
  (define-values (steps _shift)
    (for/fold ([steps '()] [shift 0]) ([s (in-list in-order)])
      (define start (+ (splice-from s) shift))
      (define size (string-length (splice-string s)))
      (values (append (for/list ([p (in-list (splice-steps s))]) (move-step p start))
                      steps)
              (+ shift size (- (splice-from s) (splice-to s))))))
  (define-values (clearing _shift2)
    (for/fold ([steps '()] [shift 0]) ([s (in-list in-order)])
      (define start (+ (splice-from s) shift))
      (define size (string-length (splice-string s)))
      (values (append (if (= size 0) '() (for/list ([key (in-list (inherited d (splice-from s) (splice-to s)))]) (take-off start (+ start size) key)))
                      steps)
              (+ shift size (- (splice-from s) (splice-to s))))))
  (define marked (for/list ([m (in-list marks)]) (move-step m (- (changes-map-pos text (pstep-from m) #:side 'after) (pstep-from m)))))
  (document-change text (append clearing steps marked)))
(define (move-step p by) (struct-copy pstep p [from (+ (pstep-from p) by)] [to (+ (pstep-to p) by)]))
;; A slice of properties as steps for text that has something before it.
(define (slice->steps slice by) (for/list ([r (in-list slice)]) (put (+ by (first r)) (+ by (second r)) (third r) (fourth r))))
(define (after d change) (let-values ([(d* _back) (change-apply change d)]) d*))

;; Steps for the break at `at`.
(define (mark at key value) (put at (add1 at) key value))
(define (mark-off at key) (take-off at (add1 at) key))
(define (mark-span at key n) (if (> n 1) (mark at key n) (mark-off at key)))

;; ---- a table as it reads ----------------------------------------------------------------------------------

;; The change that puts in what the table t of d is read to have: missing cells and breaks, and spans as they are; #f when
;; nothing is missing.
(define (even-out d t)
  (define rows (text-table-rows t))
  (define columns (text-table-column-count t))
  (define splices
    (append
     (for*/list ([r (in-list rows)]
                 [missing (in-value (for/sum ([c (in-range columns)]) (if (text-table-cell-break (table-slot t (text-table-row-index r) c)) 0 1)))]
                 [row-break? (in-value (and (text-table-row-break r) #t))]
                 #:unless (and (= missing 0) row-break?))
       (splice (row-end r) (row-end r) (make-string (if row-break? missing (add1 missing)) #\newline)
               (append (if (> missing 0) (list (put 0 missing 'ends 'cell)) '())
                       (if row-break? '() (list (mark missing 'ends 'row))))))
     (if (text-table-break t) '() (list (splice (table-end t) (table-end t) "\n" (list (mark 0 'ends 'table)))))))
  (define marks
    (for*/list ([r (in-range (length rows))] [c (in-range columns)]
                [cell (in-value (table-slot t r c))] #:when (text-table-cell-break cell)
                [seen (in-value (text-table-cell-ref t r c))]
                [itself? (in-value (and (= (text-table-cell-row seen) r) (= (text-table-cell-column seen) c)))]
                [span (in-list (list (cons 'row-span (text-table-cell-row-span seen)) (cons 'column-span (text-table-cell-column-span seen))))]
                [n (in-value (if itself? (cdr span) 1))]
                [said (in-value (hash-ref (text-table-cell-properties cell) (car span) #f))]
                #:unless (if (= n 1) (not said) (equal? said n)))
      (mark-span (text-table-cell-break cell) (car span) n)))
  (and (or (pair? splices) (pair? marks)) (build d splices marks)))

;; What a command does with the cell at pos: edit gets the text, the table and the cell, when every cell has its break and
;; its spans are true, and gives a change, or #f, and the row and column of the cell the caret goes to. Two values: the
;; whole change and a selection, or two #f when there is no cell or nothing to do.
(define (edit-table d pos edit)
  (define t0 (text-table-at d pos))
  (define cell0 (and t0 (text-table-cell-at t0 pos)))
  (define evened (and cell0 (even-out d t0)))
  (define d1 (if evened (after d evened) d))
  (define t1 (if evened (text-table-at d1 (text-table-from t0)) t0))
  (define-values (change row column)
    (if cell0
        (edit d1 t1 (text-table-cell-ref t1 (text-table-cell-row cell0) (text-table-cell-column cell0)))
        (values #f #f #f)))
  (cond
    [(not change) (values #f #f)]
    [else
     (define t2 (and row (text-table-at (after d1 change) (text-table-from t1))))
     (values (if evened (change-compose evened change) change)
             (selection-cursor (if t2 (text-table-cell-from (text-table-cell-ref t2 row column)) (text-table-from t1))))]))

(define (cells-of t) (append-map text-table-row-cells (text-table-rows t)))

;; ---- the commands -------------------------------------------------------------------------------------------

;; A table as text: rows, a list of lists of cells, each a string or a styled text. A line break in a cell ends a paragraph.
;; lines, margins, indent, align: what the table says of them (table-look.rkt). heading-rows: how many of the first rows stand again on each page.
;; row-heights: what the first rows say of theirs, each as 'row-height has it or #f.
(define (table-text rows #:column-widths [widths #f] #:lines [lines #f] #:margins [margins #f] #:heading-rows [heading-rows 0]
                    #:row-heights [heights '()] #:indent [indent #f] #:align [align #f])
  (define (cell-text cell)
    (define st (if (string? cell) (styled-text cell '()) cell))
    (define s (styled-text-string st))
    (styled-text (string-append s "\n")
                 (append (filter (lambda (r) (not (memq (third r) table-keys))) (styled-text-properties st))
                         (for/list ([i (in-list (newlines s))]) (list i (add1 i) 'ends 'cell-paragraph))
                         (list (list (string-length s) (add1 (string-length s)) 'ends 'cell)))))
  (styled-text-join
   (append (append* (for/list ([row (in-list rows)] [height (in-sequences heights (in-cycle '(#f)))] [i (in-naturals)])
                      (append (map cell-text row) (list (styled-text "\n" (cons '(0 1 ends row) (append (if (< i heading-rows) '((0 1 heading-row #t)) '())
                                                                                                                  (if height (list (list 0 1 'row-height height)) '()))))))))
           (list (styled-text "\n" (cons '(0 1 ends table)
                                                (for/list ([key (in-list '(column-widths table-lines cell-margins table-indent table-align))]
                                                           [value (in-list (list widths lines margins indent align))] #:when value)
                                                  (list 0 1 key value))))))))

;; table, a styled text whose last break ends a table, put in at pos: before the paragraph when pos is at its start, else
;; between its two parts. Nothing when pos is in a table. Without merged-cells? the cells come in apart.
(define (insert-table d pos table #:merged-cells? [merged-cells? #t])
  (define s (styled-text-string table))
  (define size (string-length s))
  (unless (and (string-suffix? s "\n")
               (for/or ([r (in-list (styled-text-properties table))])
                 (and (eq? (third r) 'ends) (eq? (fourth r) 'table) (< (first r) size) (= (second r) size))))
    (raise-argument-error 'insert-table "a styled text whose last line break ends a table" table))
  (cond
    [(table-range d pos) (values #f #f)]
    [else
     (define split? (> pos (line-start d pos)))
     (define b (and split? (break-after d pos)))
     (define starts (if b (for*/list ([key (in-list start-keys)] [value (in-value (hash-ref (line-break-properties b) key #f))] #:when value) (cons key value)) '()))
     (define start (if split? 1 0))
     (define slice (if merged-cells? (styled-text-properties table) (filter (lambda (r) (not (memq (third r) span-keys))) (styled-text-properties table))))
     (values (build d (list (splice pos pos (if split? (string-append "\n" s) s)
                                    (append (if b (for/list ([p (in-list (continued b))]) (mark 0 (car p) (cdr p))) '())
                                            (for/list ([p (in-list starts)]) (mark 0 (car p) (cdr p)))
                                            (slice->steps slice start))))
                      (for/list ([p (in-list starts)]) (mark-off (line-break-pos b) (car p))))
             (selection-cursor (+ pos start)))]))

;; The cells of table, a styled text that is a table, put over the cells from the one at pos on, to the right and down: the text, the fill, the lines
;; and the sizes of each. Rows and columns are added where the table has too few. A merged cell that is only partly among
;; those is taken apart, and cells beyond them stay as they are. Without merged-cells? each has the size of one. Nothing
;; outside a table, or when the table would be larger than a pasted one may be.
(define (paste-table-cells d pos table #:merged-cells? [merged-cells? #t])
  (define source (styled-text-document table))
  (define s (text-table-at source 0))
  (unless (and s (= (text-table-to s) (string-length (styled-text-string table))))
    (raise-argument-error 'paste-table-cells "a styled text that is one table" table))
  (define-values (height width) (values (table-row-count s) (text-table-column-count s)))
  (edit-table d pos
    (lambda (d t cell)
      (define-values (top left) (values (text-table-cell-row cell) (text-table-cell-column cell)))
      (define-values (rows columns) (values (table-row-count t) (text-table-column-count t)))
      (define-values (all-rows all-columns) (values (max rows (+ top height)) (max columns (+ left width))))
      (define (among? r c) (and (<= top r) (< r (+ top height)) (<= left c) (< c (+ left width))))
      ;; what goes into a place: a string, its steps, and the steps of its break when that is at a place
      (define (words r c)
        (define slot (table-slot s (- r top) (- c left)))
        (define-values (from to) (values (text-table-cell-from slot) (text-table-cell-to slot)))
        (define str (rope-ref-string (document-text source) from to))
        (values str (append (slice->steps (filter (lambda (r) (not (memq (third r) table-keys))) (property-set-slice (document-properties source) from to)) 0)
                            (for/list ([i (in-list (newlines str))]) (mark i 'ends 'cell-paragraph)))))
      (define (break-marks r c at had)
        (define-values (i j) (values (- r top) (- c left)))
        (define properties (text-table-cell-properties (table-slot s i j)))
        (define seen (text-table-cell-ref s i j))
        (define itself? (and merged-cells? (= (text-table-cell-row seen) i) (= (text-table-cell-column seen) j)))
        (append (for/list ([key (in-list paragraph-keys)] #:when (or (hash-has-key? properties key) (hash-has-key? had key)))
                  (if (hash-has-key? properties key) (mark at key (hash-ref properties key)) (mark-off at key)))
                (for/list ([key (in-list cell-look-keys)] #:when (hash-has-key? properties key)) (mark at key (hash-ref properties key)))
                (for/list ([key (in-list span-keys)] [n (in-list (list (text-table-cell-column-span seen) (text-table-cell-row-span seen)))]
                           #:when (or (and itself? (> n 1)) (hash-has-key? had key)))
                  (mark-span at key (if itself? n 1)))))
      ;; the places of a row from one column to another, as one text to put in at `at`
      (define (new-places at r from to end)
        (define-values (strings steps length)
          (for/fold ([strings '()] [steps '()] [length 0]) ([c (in-range from to)])
            (define-values (str own) (if (among? r c) (words r c) (values "" '())))
            (define b (+ length (string-length str)))
            (values (list* "\n" str strings)
                    (append (for/list ([p (in-list own)]) (move-step p length))
                            (cons (mark b 'ends 'cell) (if (among? r c) (break-marks r c b (hash)) '()))
                            steps)
                    (add1 b))))
        (splice at at (string-append* (reverse (cons end strings))) (if (string=? end "") steps (cons (mark length 'ends 'row) steps))))
      (define old
        (for*/list ([r (in-range top (min rows (+ top height)))] [c (in-range left (min columns (+ left width)))]) (table-slot t r c)))
      (define bottom (text-table-row-to (table-row t (sub1 rows))))
      (define added
        (for/list ([r (in-range rows all-rows)]) (new-places bottom r 0 all-columns "\n")))
      (define apart
        (for*/list ([c (in-list (cells-of t))]
                    #:unless (among? (text-table-cell-row c) (text-table-cell-column c))
                    #:when (for*/or ([i (in-range (text-table-cell-row c) (row-stop c))] [j (in-range (text-table-cell-column c) (column-stop c))]) (among? i j))
                    [key (in-list span-keys)])
          (mark-off (text-table-cell-break c) key)))
      (cond
        [(and (or (> all-rows rows) (> all-columns columns)) (> (* all-rows all-columns) cell-limit)) (values #f #f #f)]
        [else
         (values
          (build d
                 (append
                  (for/list ([slot (in-list old)])
                    (define-values (str steps) (words (text-table-cell-row slot) (text-table-cell-column slot)))
                    (splice (text-table-cell-from slot) (text-table-cell-to slot) str steps))
                  (if (> all-columns columns)
                      (for/list ([row (in-list (text-table-rows t))]) (new-places (row-end row) (text-table-row-index row) columns all-columns ""))
                      '())
                  (if (null? added) '() (list (joined-splices added))))
                 (append apart
                         (if (> all-columns columns)
                             (set-widths t (append (text-table-column-widths t) (drop (text-table-column-widths s) (- columns left))))
                             '())
                         (append* (for/list ([slot (in-list old)])
                                    (break-marks (text-table-cell-row slot) (text-table-cell-column slot) (text-table-cell-break slot)
                                                 (text-table-cell-properties slot))))))
          top left)]))))
;; Splices that all go in at one place, as one.
(define (joined-splices l)
  (define-values (steps _length)
    (for/fold ([steps '()] [length 0]) ([s (in-list l)])
      (values (append (for/list ([p (in-list (splice-steps s))]) (move-step p length)) steps) (+ length (string-length (splice-string s))))))
  (splice (splice-from (car l)) (splice-to (car l)) (string-append* (map splice-string l)) steps))

;; The table that pos is in, taken out with all its text.
(define (delete-table d pos)
  (define range (table-range d pos))
  (if range
      (values (build d (list (removal (car range) (cdr range)))) (selection-cursor (car range)))
      (values #f #f)))
(define (all-of-it d t) (values (build d (list (removal (text-table-from t) (text-table-to t)))) #f #f))

;; What follows from..to starts a new page (rally #436), and from..to goes: a paragraph is divided there, and one with text that starts there is
;; only told so, or told not to when it does. Nothing in a table.
(define (insert-page-break d from to)
  (define n (length-of d))
  (define b (break-after d to))
  (define (mark at) (list (put at (add1 at) 'page-break-before #t)))
  (cond
    [(or (table-range d from) (table-range d to)) (values #f #f)]
    ;; at the start of a paragraph that is not empty: it is told so, or where it does so already, not to
    [(and (= from to (line-start d from)) (< 0 from (if b (line-break-end b) n)))
     (define at (and b (line-break-pos b)))
     (values (cond [(not b) (document-change (changes-single n n n "\n") (mark n))]
                   [(hash-ref (line-break-properties b) 'page-break-before #f) (document-change (changes-empty n) (list (take-off at (add1 at) 'page-break-before)))]
                   [else (document-change (changes-empty n) (mark at))])
             (selection-cursor from))]
    [else
     ;; the last paragraph gets a break, which holds what is said of it
     (define replaced (cond [b (list (list from to "\n"))] [(= to n) (list (list from to "\n\n"))] [else (list (list from to "\n") (list n n "\n"))]))
     (define c (changes n replaced))
     (define-values (change _moved)
       (keep-tables-whole d (document-change c (mark (if b (changes-map-pos c (line-break-pos b) #:side 'after) (sub1 (changes-new-length c)))))))
     (values change (selection-cursor (add1 from)))]))

;; An empty paragraph above the table that pos is in: at the start of a text there is no other place to type one, since what
;; is typed at a table's start goes into its first cell.
(define (insert-paragraph-above-table d pos)
  (define range (table-range d pos))
  (if range
      (values (build d (list (splice (car range) (car range) "\n" '()))) (selection-cursor (car range)))
      (values #f #f)))

;; A new row of empty cells above or below the cell at pos; a merged cell that it goes through gets one row more.
(define (insert-table-row d pos #:where [where 'after])
  (edit-table d pos
    (lambda (d t cell)
      (define columns (text-table-column-count t))
      (define k (if (eq? where 'before) (text-table-cell-row cell) (row-stop cell)))
      (define at (if (< k (table-row-count t)) (text-table-row-from (table-row t k)) (text-table-row-to (table-row t (sub1 k)))))
      (values (build d (list (splice at at (make-string (add1 columns) #\newline) (list (put 0 columns 'ends 'cell) (mark columns 'ends 'row))))
                     (for/list ([c (in-list (cells-of t))] #:when (< (text-table-cell-row c) k (row-stop c)))
                       (mark (text-table-cell-break c) 'row-span (add1 (text-table-cell-row-span c)))))
              k (text-table-cell-column cell)))))

;; A new column of empty cells before or after the cell at pos, as wide as the one before it, or after it when it is the
;; first; a merged cell that it goes through gets one column more.
(define (insert-table-column d pos #:where [where 'after])
  (edit-table d pos
    (lambda (d t cell)
      (define k (if (eq? where 'before) (text-table-cell-column cell) (column-stop cell)))
      (define widths (text-table-column-widths t))
      (define-values (left right) (split-at widths k))
      (values (build d (for/list ([r (in-list (text-table-rows t))])
                         (define at (if (< k (text-table-column-count t)) (text-table-cell-from (table-slot t (text-table-row-index r) k)) (row-end r)))
                         (splice at at "\n" (list (mark 0 'ends 'cell))))
                     (append (set-widths t (append left (list (if (null? left) (car right) (last left))) right))
                             (for/list ([c (in-list (cells-of t))] #:when (< (text-table-cell-column c) k (column-stop c)))
                               (mark (text-table-cell-break c) 'column-span (add1 (text-table-cell-column-span c))))))
              (text-table-cell-row cell) k))))
(define (set-widths t widths)
  (if (ormap values (text-table-column-widths t)) (list (mark (text-table-break t) 'column-widths widths)) '()))

;; The rows of the cell at pos taken out, more than one when it is merged; the table when it has no others.
(define (delete-table-row d pos)
  (edit-table d pos
    (lambda (d t cell)
      (define-values (from to) (values (text-table-cell-row cell) (row-stop cell)))
      (cond
        [(= (- to from) (table-row-count t)) (all-of-it d t)]
        [else
         ;; merged cells that start above, and those that go on below and move there
         (define-values (above below)
           (values (filter (lambda (c) (< (text-table-cell-row c) from (row-stop c))) (cells-of t))
                   (filter (lambda (c) (and (<= from (text-table-cell-row c)) (< (text-table-cell-row c) to (row-stop c)))) (cells-of t))))
         (define (target c) (table-slot t to (text-table-cell-column c)))
         (values (build d (cons (removal (text-table-row-from (table-row t from)) (text-table-row-to (table-row t (sub1 to))))
                                (for/list ([c (in-list below)])
                                  (define at (text-table-cell-from (target c)))
                                  (define st (text-of d c))
                                  (splice at at (styled-text-string st) (slice->steps (styled-text-properties st) 0))))
                        (append (for/list ([c (in-list above)])
                                  (mark-span (text-table-cell-break c) 'row-span (- (text-table-cell-row-span c) (- (min (row-stop c) to) from))))
                                (append-map (lambda (c) (move-cell c (target c) (- (row-stop c) to))) below)))
                 (min from (- (table-row-count t) (- to from) 1)) (text-table-cell-column cell))]))))
(define (text-of d cell)
  (define-values (from to) (values (text-table-cell-from cell) (text-table-cell-to cell)))
  (styled-text (rope-ref-string (document-text d) from to) (property-set-slice (document-properties d) from to)))
;; What the break of target, a covered cell, says once it is the cell c, with so many rows.
(define (move-cell c target rows)
  (define at (text-table-cell-break target))
  (define properties (text-table-cell-properties c))
  (append (for/list ([key (in-list (append cell-look-keys paragraph-keys))]
                     #:when (and (hash-has-key? (text-table-cell-properties target) key) (not (hash-has-key? properties key))))
            (mark-off at key))
          (for/list ([(key value) (in-hash properties)] #:unless (memq key '(ends row-span))) (mark at key value))
          (if (> rows 1) (list (mark at 'row-span rows)) '())))

;; The columns of the cell at pos taken out, more than one when it is merged; the table when it has no others.
(define (delete-table-column d pos)
  (edit-table d pos
    (lambda (d t cell)
      (define columns (text-table-column-count t))
      (define-values (from to) (values (text-table-cell-column cell) (column-stop cell)))
      (define gone (- to from))
      (define (start r c) (text-table-cell-from (table-slot t r c)))
      (define (stop r c) (add1 (text-table-cell-break (table-slot t r c))))
      ;; a merged cell that goes on after them stays where it is, and cells that it covers go in its place
      (define (goes-on? c) (and (<= from (text-table-cell-column c)) (< (text-table-cell-column c) to (column-stop c))))
      (cond
        [(= gone columns) (all-of-it d t)]
        [else
         (define widths (text-table-column-widths t))
         (values (build d (append* (for/list ([row (in-list (text-table-rows t))])
                                     (define r (text-table-row-index row))
                                     (define stays (findf goes-on? (text-table-row-cells row)))
                                     (define c (and stays (text-table-cell-column stays)))
                                     (if stays
                                         (list (removal (start r from) (start r c)) (removal (start r (add1 c)) (stop r to)))
                                         (list (removal (start r from) (stop r (sub1 to)))))))
                        (append (set-widths t (append (take widths from) (drop widths to)))
                                (for/list ([c (in-list (cells-of t))]
                                           #:when (or (goes-on? c) (< (text-table-cell-column c) from (column-stop c))))
                                  (mark-span (text-table-cell-break c) 'column-span
                                             (- (text-table-cell-column-span c)
                                                (- (min (column-stop c) to) (max (text-table-cell-column c) from)))))))
                 (text-table-cell-row cell) (min from (- columns gone 1)))]))))

;; The cells from the one at `from` to the one at `to`, as corners, made one, with those that a merged cell among them
;; reaches. Nothing when that is one cell already, when the two are not in one table, or without merged-cells?.
(define (merge-table-cells d from to #:merged-cells? [merged-cells? #t])
  (define t0 (and merged-cells? (text-table-at d from)))
  (define other (and t0 (text-table-cell-at t0 to)))
  (if other
      (edit-table d from
        (lambda (d t cell)
          (merge d t cell (text-table-cell-ref t (text-table-cell-row other) (text-table-cell-column other)))))
      (values #f #f)))
(define (merge d t a b)
  (define-values (top left bottom right) (cells-rectangle t a b))
  (define cells (text-table-cells-between t a b))
  (define into (car cells))
  (define (has-text? c) (< (text-table-cell-from c) (text-table-cell-to c)))
  (define moving (filter has-text? (cdr cells)))
  (define at (text-table-cell-break into))
  ;; the texts one after another, each but the first after a break that says what the one before it did of its last paragraph
  (define-values (added _last)
    (for/fold ([sts '()] [before (and (has-text? into) into)] #:result (values (reverse sts) before)) ([c (in-list moving)])
      (values (list* (text-of d c)
                     (if before (styled-text "\n" (cons '(0 1 ends cell-paragraph) (paragraph-slice before))) (styled-text "" '()))
                     sts)
              c)))
  (define text (styled-text-join added))
  (define last-paragraph (if (pair? moving) (last moving) into))
  (cond
    [(null? (cdr cells)) (values #f #f #f)]
    [else
     (values
      (build d (cons (splice (text-table-cell-to into) (text-table-cell-to into) (styled-text-string text) (slice->steps (styled-text-properties text) 0))
                     (for/list ([c (in-list moving)]) (removal (text-table-cell-from c) (text-table-cell-to c))))
             (append (for/list ([key (in-list paragraph-keys)]
                                #:when (and (hash-has-key? (text-table-cell-properties into) key)
                                            (not (hash-has-key? (text-table-cell-properties last-paragraph) key))))
                       (mark-off at key))
                     (for/list ([r (in-list (paragraph-slice last-paragraph))]) (mark at (third r) (fourth r)))
                     (list (mark-span at 'row-span (- bottom top)) (mark-span at 'column-span (- right left)))
                     (for*/list ([c (in-list (cdr cells))] [key (in-list span-keys)] #:when (hash-has-key? (text-table-cell-properties c) key))
                       (mark-off (text-table-cell-break c) key))))
      top left)]))
;; What the break of a cell says of its last paragraph, for a break that is a text of its own.
(define (paragraph-slice cell)
  (for/list ([(key value) (in-hash (text-table-cell-properties cell))] #:when (memq key paragraph-keys)) (list 0 1 key value)))

;; The merged cell at pos taken apart: its text stays in the first of the cells. Nothing when it is not merged.
(define (split-table-cell d pos)
  (edit-table d pos
    (lambda (d t cell)
      (if (and (= (text-table-cell-row-span cell) 1) (= (text-table-cell-column-span cell) 1))
          (values #f #f #f)
          (values (build d '() (for/list ([key (in-list span-keys)] #:when (hash-has-key? (text-table-cell-properties cell) key))
                                 (mark-off (text-table-cell-break cell) key)))
                  (text-table-cell-row cell) (text-table-cell-column cell))))))
