#lang racket/base
;; What the line breaks of a rich text say (rally #363), for paragraphs.rkt, tables.rkt and table-changes.rkt. A rich text is
;; a document (document-changes.rkt), a text with its properties: there is no list of blocks beside it. What is said of a
;; paragraph, a cell, a row or a table is a property of the line break that ends it, as Word keeps it in its marks.
;;
;;   'ends            what the break ends: 'cell-paragraph, a paragraph with more of its cell after it; 'cell; 'row; 'table.
;;                    Without it, or with a value that is none of these, it ends a plain paragraph.
;;   'column-span 'row-span 'fill    on a cell's break; 'column-widths on a table's (tables.rkt)
;;   'table-lines 'cell-margins 'heading-row 'cell-top ...    how a table looks (table-look.rkt)
;;   'align ...       of the paragraph that the break ends, also the last one of a cell (paragraphs.rkt)
;;
;; Choices:
;; - Each of these is a property of its own, and not all of them one value: two sources that set two of them on one break
;;   can then each be undone without the other.
;; - They are read at line breaks only. Two equal ranges that touch are one range (properties.rkt), so what is typed
;;   between the breaks of two empty cells is inside their range and has their properties too, though it ends nothing.
;;   rich-text-change (table-changes.rkt) takes them off again.
;; - A key that is not here is a program's own. It is kept wherever it is.
(require racket/list "rope.rkt" "properties.rkt" "document-changes.rkt" "number-words.rkt")
(provide (struct-out line-break) table-keys paragraph-keys start-keys paragraph-attribute? break-kind breaks-in break-after line-start)

(define table-keys '(ends column-span row-span fill cell-top cell-end cell-bottom cell-start vertical-align
                     column-widths table-lines cell-margins table-indent table-align heading-row row-height))
(define paragraph-keys '(align indent-start indent-end indent-first space-before space-after line-spacing tab-stops
                         border-top border-end border-bottom border-start background
                         list-level list-marker list-format list-start
                         page-break-before section keep-with-next keep-together))
;; Those that say something of where a paragraph starts, though its break at the end holds them: of the paragraphs that one is divided
;; into only the first has them, and paragraphs that are joined have what the first of them did.
(define start-keys '(page-break-before section list-start))

;; Whether a paragraph can have the attribute with this value (paragraphs.rkt says what each is).
(define (paragraph-attribute? key value)
  (case key
    [(align) (and (memq value '(start center end justify)) #t)]
    [(indent-start indent-end space-before space-after) (and (rational? value) (>= value 0))]
    [(indent-first) (rational? value)]
    [(line-spacing) (and (rational? value) (>= value 1))]
    [(tab-stops) (and (pair? value) (list? value) (andmap tab-stop? value))]
    [(border-top border-end border-bottom border-start)
     (or (width? value) (and (list? value) (= (length value) 2) (width? (car value)) (string? (cadr value))))]
    [(background) (or (string? value) (and (symbol? value) #t))]
    [(list-level) (exact-positive-integer? value)]
    [(list-marker) (or (eq? value 'bullet) (eq? value 'none) (and (memq value counting-markers) #t))]
    [(list-format) (and (string? value) (< 0 (string-length value) 100) (not (regexp-match? #rx"[\r\n\t\u2028\u2029]" value)))]
    [(list-start) (or (eq? value 'continue) (exact-nonnegative-integer? value))]
    [(page-break-before keep-with-next keep-together) (eq? value #t)]
    [(section) (or (symbol? value) (string? value) (exact-nonnegative-integer? value))]
    [else #f]))
(define (width? v) (and (rational? v) (> v 0)))
(define (tab-stop? v)
  (and (list? v) (= (length v) 3) (width? (car v)) (memq (cadr v) '(start center end decimal)) (memq (caddr v) '(#f dots line)) #t))

;; What a break with these properties ends, #f for a plain paragraph.
(define (break-kind properties)
  (define kind (hash-ref properties 'ends #f))
  (and (memq kind '(cell-paragraph cell row table)) kind))

;; pos: where the "\n" is. end: where the line's text ends, before the "\r" if there is one. properties: a hash
(struct line-break (pos end properties) #:transparent)

;; The breaks from..to, first to last. One pass over the text and the properties of that stretch.
(define (breaks-in d from to)
  (define text (document-text d))
  (define str (rope-ref-string text from to))
  (define (return-before? i)
    (cond [(> i from) (char=? (string-ref str (- i from 1)) #\return)]
          [else (and (> i 0) (char=? (rope-char-ref text (sub1 i)) #\return))]))
  ;; later: the property ranges that start after the last break; open: those that started and may reach the next
  (for/fold ([found '()] [open '()] [later (property-set-in (document-properties d) from to)] #:result (reverse found))
            ([ch (in-string str)] [i (in-naturals from)] #:when (char=? ch #\newline))
    (define-values (started rest) (splitf-at later (lambda (r) (<= (first r) i))))
    (define here (filter (lambda (r) (> (second r) i)) (append started open)))
    (values (cons (line-break i (if (return-before? i) (sub1 i) i) (for/hash ([r (in-list here)]) (values (third r) (fourth r)))) found)
            here rest)))

;; The break that ends the line pos is on, #f on the last line, which has none.
(define (break-after d pos)
  (define text (document-text d))
  (define line (rope-offset->line text pos))
  (and (< line (rope-line-count text))
       (let ([at (sub1 (rope-line->offset text (add1 line)))]) (car (breaks-in d at (add1 at))))))

(define (line-start d pos)
  (define text (document-text d))
  (rope-line->offset text (rope-offset->line text pos)))
