#lang racket/base
;; An HTML page read into styled text: its elements one inside another, and a table as one where that is asked for.
(require racket/string "../text-runs.rkt" "../table-text.rkt" "../lists.rkt"
         "source.rkt" "page.rkt" "context.rkt")
(provide html->styled-text read-html)

;; ---- a table ----------------------------------------------------------------------------------------------------------

;; The table that is read as one. rows: its rows so far, the last one first, each its cells, the last one first.
;; cells: how many tags for cells and columns it has had. cell: what the open cell is given, a procedure of its text, or #f. widths: of columns, the last one first.
;; heading-rows: how many of the rows from the first on are in its head. rtl?: whether its first column is at the right. heights: a row's number, from 0
;; -> how high it is, as 'row-height has it. more: what its break says of where it is, a list of (key . value).
(struct open-table (heights more [rows #:mutable] [cell #:mutable] [widths #:mutable] [cells #:mutable] [head? #:mutable] [heading-rows #:mutable] rtl?))
(define (span-of attributes key) (min cell-limit (let ([n (or (small-number (hash-ref attributes key "1")) 1)]) (if (= n 0) (if (eq? key 'rowspan) cell-limit 1) n))))
(define (width-of c) (let ([w (context-width c)]) (and w (> w 0) w)))
(define (add-row! t [c #f])
  (define n (length (open-table-rows t)))
  (when c (add-height! t n c))
  (when (and (open-table-head? t) (= n (open-table-heading-rows t))) (set-open-table-heading-rows! t (add1 n)))
  (set-open-table-rows! t (cons '() (open-table-rows t))))
;; What a row or a cell in it says of how high the row is: the most of all.
(define (add-height! t row c)
  (define-values (height exactly?) (values (hash-ref (context-look c) 'height #f) (hash-ref (context-look c) 'exactly? #f)))
  (define old (hash-ref (open-table-heights t) row #f))
  (define-values (known known-exactly?) (values (cond [(pair? old) (cadr old)] [else (or old 0)]) (pair? old)))
  (define most (max known (or height 0)))
  (when (> most 0) (hash-set! (open-table-heights t) row (if (or exactly? known-exactly?) (list 'exactly most) most))))
(define (place-of c rtl?)
  (define look (context-look c))
  (define align (hash-ref look 'align #f))
  (define indent (hash-ref look (if rtl? 'indent-right 'indent-left) #f))
  (cond [(eq? align 'center) '((table-align . center))]
        [(eq? align (if rtl? 'left 'right)) '((table-align . end))]
        [(and (rational? indent) (not (zero? indent))) (list (cons 'table-indent indent))]
        [else '()]))
(define (add-widths! t attributes c)
  (define n (span-of attributes 'span))
  (set-open-table-cells! t (add1 (open-table-cells t)))
  ;; past the limit the next cell ends the table, so its widths no longer matter
  (when (and (<= (open-table-cells t) cell-limit) (<= (+ n (length (open-table-widths t))) column-limit))
    (set-open-table-widths! t (append (for/list ([_ (in-range n)]) (width-of c)) (open-table-widths t)))))

;; ---- reading --------------------------------------------------------------------------------------------------------

(define (html->styled-text s #:rich? [rich? #f]) (read-html s rich?))
(define (read-html source rich?)
  (unless (string? source) (raise-argument-error 'html->styled-text "string?" source))
  (define s (if (<= (string-length source) input-limit) (one-empty-line source) source))
  (and (<= (string-length s) input-limit)
       (or (and rich? (let ([st (let/ec stop (read-page s (lambda () (stop #f))))]) (and st (without-needless-starts st))))
           (read-page s #f))))

;; LibreOffice writes an empty paragraph as one of two breaks, which is two empty lines anywhere else (#433).
(define (one-empty-line s)
  (if (regexp-match? #rx"content=\"(?:LibreOffice|OpenOffice)" s 0 (min 1000 (string-length s)))
      (regexp-replace* #px"(<p[^<>]{0,300}>)<br/>\\s{0,20}<br/>\\s{0,20}</p>" s "\\1<br/></p>")
      s))

;; What is read of a page.
;; now: what is read goes here, a page for the text between two tables and one for each cell. pieces: the styled texts before it, the last one first.
;; table: the table that is read, or #f. outside: the page around the cell that is read, or #f.
;; too-large: #f to read tables as lines, else what to call when there is more in them than may be. It does not return.
(struct reading ([now #:mutable] [pieces #:mutable] [table #:mutable] [outside #:mutable] too-large))

(define (add-piece! r st) (set-reading-pieces! r (cons (or st ((reading-too-large r))) (reading-pieces r))))
;; Whether the table that is read is in no cell now, so that a row, a cell or a column's width would be its own.
(define (between-cells? r) (and (reading-table r) (not (reading-outside r))))
(define (open-table! r attributes c)
  (define rtl? (equal? (string-downcase (hash-ref attributes 'dir "")) "rtl"))
  (set-reading-table! r (open-table (make-hasheqv) (place-of c rtl?) '() #f '() 0 #f 0 rtl?)))
(define (add-column! r attributes c)
  (add-widths! (reading-table r) attributes c)
  (when (> (open-table-cells (reading-table r)) cell-limit) ((reading-too-large r))))
(define (open-cell! r attributes c)
  (define table (reading-table r))
  (when (null? (open-table-rows table)) (add-row! table))
  (set-open-table-cells! table (add1 (open-table-cells table)))
  (when (> (open-table-cells table) cell-limit) ((reading-too-large r)))
  (define-values (rows columns) (values (span-of attributes 'rowspan) (span-of attributes 'colspan)))
  (when (= rows 1) (add-height! table (sub1 (length (open-table-rows table))) c))
  (set-open-table-cell! table (lambda (st) (cell-text st rows columns (look-of c (open-table-rtl? table)) (and (= columns 1) (width-of c)))))
  (set-reading-outside! r (reading-now r))
  (set-reading-now! r (make-page)))
(define (look-of c rtl?)
  (define look (if (context-fill c) (hash-set (context-look c) 'fill (context-fill c)) (context-look c)))
  (define-values (left right) (values (hash-ref look 'cell-start #f) (hash-ref look 'cell-end #f)))
  (define (with look key v) (if v (hash-set look key v) (hash-remove look key)))
  (cond [rtl? (define turned (with (with look 'cell-start right) 'cell-end left))
              (define m (hash-ref look 'margins #f))
              (with turned 'margins (and m (list (car m) (cadddr m) (caddr m) (cadr m))))]
        [else look]))
(define (close-cell! r)
  (define table (reading-table r))
  (define cell ((open-table-cell table) (or (page-paragraphs (reading-now r) 1) ((reading-too-large r)))))
  (define rows (open-table-rows table))
  (set-open-table-rows! table (cons (cons cell (car rows)) (cdr rows)))
  (set-open-table-cell! table #f)
  (set-reading-now! r (reading-outside r))
  (set-reading-outside! r #f))
(define (close-table! r)
  (when (reading-outside r) (close-cell! r))
  (define rows (reverse (map reverse (open-table-rows (reading-table r)))))
  (when (ormap pair? rows)
    (add-piece! r (page-paragraphs (reading-now r) 0))
    (add-piece! r (cells->table rows (reverse (open-table-widths (reading-table r))) #:heading-rows (heading-rows-of rows (reading-table r))
                               #:heights (for/list ([i (in-range (length rows))]) (hash-ref (open-table-heights (reading-table r)) i #f)) #:more (open-table-more (reading-table r))))
    (set-reading-now! r (make-page)))
  (set-reading-table! r #f))
;; a head that goes over the whole table heads nothing
(define (heading-rows-of rows t) (let ([n (open-table-heading-rows t)]) (if (< n (length rows)) n 0)))
(define (finish r)
  (when (reading-table r) (close-table! r))
  (define last-piece (page-result (reading-now r)))
  (define pieces (reading-pieces r))
  (if (null? pieces) last-piece (and last-piece (pieces-result (reverse (cons last-piece pieces))))))

(define (note-paragraph! r c) (when (reading-too-large r) (set-page-now! (reading-now r) (context-attributes c))))
;; A character of the page's text, where c holds.
(define (put! r ch c)
  (define label (and (not (context-hidden? c)) (context-label c)))
  (when label (write-char ch label))
  (unless (or label (context-hidden? c))
    (note-paragraph! r c)
    (define p (reading-now r))
    (define pre? (context-pre? c))
    (case ch
      [(#\u00A0) (hard-space! p (context-style c))]
      [(#\newline #\u2028 #\u2029) (if (or pre? (not (char=? ch #\newline))) (end-line! p) (soft-space! p (context-style c)))]
      [(#\space #\page) ((if pre? hard-space! soft-space!) p (context-style c))]
      [(#\tab) ((if pre? (lambda (p style) (put-char! p ch style)) soft-space!) p (context-style c))]
      [(#\return) (unless pre? (soft-space! p (context-style c)))]
      [(#\uFEFF) (void)]
      [else (unless (char-iso-control? ch) (put-char! p ch (context-style c)))])))
(define (break! r c)
  (unless (context-hidden? c)
    (note-paragraph! r c)
    (end-line! (reading-now r))))

;; An element called name begins, in the context c. -> the context in it, and what it is of the table that is read (opened's part)
(define (begin-element! r name attributes c)
  (define too-large (reading-too-large r))
  (define named (context-inside name attributes c))
  (define item? (and too-large (equal? name "li") (not (context-hidden? named))))
  (define inside (if item? (struct-copy context named [attributes (hash-set (context-attributes named) 'item (item-of attributes named))]) named))
  (define part
    (cond [(and too-large (not (reading-table r)) (equal? name "table") (not (context-hidden? inside))) 'table]
          [(and (between-cells? r) (equal? name "tr")) 'row]
          [(and (between-cells? r) (member name '("thead" "tbody" "tfoot"))) 'head]
          [(and (between-cells? r) (member name '("td" "th"))) (if (context-hidden? inside) 'none 'cell)]
          [else #f]))
  (define p (reading-now r))
  (case part
    [(table) (block-edge! p name) (open-table! r attributes inside)]
    [(head) (set-open-table-head?! (reading-table r) (equal? name "thead"))]
    [(row) (unless (context-hidden? inside) (add-row! (reading-table r) inside))]
    [(cell) (open-cell! r attributes inside)]
    [(none) (void)]
    [else
     (cond [(equal? name "tr") (start-row! p)]
           [(member name '("td" "th")) (start-cell! p)]
           [(block? name) (block-edge! p name)])])
  (when (equal? name "li")
    (set-page-prefix! (reading-now r) (and (not (or item? (context-hidden? inside))) (item-prefix (context-numbering inside)))))
  (values inside part))
(define (end-element! r e)       ; e: an opened
  (when (block? (opened-name e)) (block-edge! (reading-now r) (opened-name e)))
  (when (equal? (opened-name e) "li") (set-page-prefix! (reading-now r) #f))
  (case (opened-part e) [(cell) (close-cell! r)] [(table) (close-table! r)] [(head) (when (reading-table r) (set-open-table-head?! (reading-table r) #f))] [else (void)]))
;; Which open element ends where one called name begins, or #f: a paragraph where the next one does.
(define (ended-where name open)
  (define-values (ends barriers) (ended-by name))
  (for/or ([end (in-list ends)])
    (and (find-open end open (lambda (e) (if barriers
                                             (member (opened-name e) barriers)
                                             (or (block? (opened-name e)) (member (opened-name e) '("td" "th"))))))
         end)))

;; too-large: as in reading
(define (read-page s too-large)
  (define n (string-length s))
  (define r (reading (make-page) '() #f #f too-large))
  ;; at: the index in s. open: the open elements, the innermost first, depth of them. c: the context there
  (let loop ([at 0] [open '()] [depth 0] [c (context plain-style #f #f #f plain-style #f #f 'bullet #f (and too-large (make-hasheqv)) (hasheq))])
    (define (close-to name more) ; ends the open elements up to the innermost called name, and goes on with (more open depth c)
      (let pop ([open open] [depth depth])
        (define e (car open))
        (end-element! r e)
        (if (equal? (opened-name e) name) (more (cdr open) (sub1 depth) (opened-outside e)) (pop (cdr open) (sub1 depth)))))
    (cond
      [(> depth depth-limit) #f]
      [(>= at n) (finish r)]
      [else
       (define ch (string-ref s at))
       (define next (if (< (add1 at) n) (string-ref s (add1 at)) #\nul))
       (cond
         [(char=? ch #\&)
          (define-values (decoded after) (read-entity s at n))
          (put! r decoded c)
          (loop after open depth c)]
         [(not (char=? ch #\<)) (put! r ch c) (loop (add1 at) open depth c)]
         [(starts? s at n "<!--") (loop (after-string s (+ at 4) n "-->") open depth c)]
         [(memv next '(#\! #\?)) (loop (after-string s at n ">") open depth c)]
         [(and (char=? next #\/) (< (+ at 2) n) (letter? (string-ref s (+ at 2))))
          (define-values (name after-name) (read-name s (+ at 2) n))
          (define after (after-string s after-name n ">"))
          (define found (find-open name open (lambda (e) (and (not (block? name)) (block? (opened-name e))))))
          (if found
              (close-to name (lambda (open depth c) (loop after open depth c)))
              (loop after open depth c))]
         [(letter? next)
          (define-values (name after-name) (read-name s (add1 at) n))
          (define-values (attributes closed? after) (read-attributes s after-name n))
          (cond
            [(member name skipped-names) (loop (if closed? after (after-element s after n name)) open depth c)]
            [(equal? name "br") (break! r c) (loop after open depth c)]
            [(and (equal? name "col") (between-cells? r))
             (add-column! r attributes (context-inside name attributes c))
             (loop after open depth c)]
            [(member name empty-names) (when (equal? name "hr") (block-edge! (reading-now r) name)) (loop after open depth c)]
            [(and closed? (string-contains? name ":")) (loop after open depth c)]   ; Word's <o:p/>
            [else
             (define (start open depth c)
               (define-values (inside part) (begin-element! r name attributes c))
               ;; a line break right after <pre> is the source's own
               (define from (if (and (equal? name "pre") (< after n) (char=? (string-ref s after) #\newline)) (add1 after) after))
               (loop from (cons (opened name c part) open) (add1 depth) inside))
             (define ended (ended-where name open))
             (if ended (close-to ended start) (start open depth c))])]
         [else (put! r ch c) (loop (add1 at) open depth c)])])))

;; Whether an element called name is open, with none for which stop? holds further in.
(define (find-open name open stop?)
  (let loop ([open open])
    (cond [(null? open) #f]
          [(equal? (opened-name (car open)) name) #t]
          [(stop? (car open)) #f]
          [else (loop (cdr open))])))

(define (item-prefix list-of)
  (define indent (make-string (if list-of (min 8 (numbering-depth list-of)) 0) #\tab))
  (cond [(and list-of (numbering-ordered? list-of))
         (define i (numbering-next list-of))
         (set-numbering-next! list-of (add1 i))
         (format "~a~a. " indent i)]
        [else (string-append indent "\u2022 ")]))
