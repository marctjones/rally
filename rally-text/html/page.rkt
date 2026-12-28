#lang racket/base
;; What is read of a page so far: its characters with their styles, its lines, and the attributes of its paragraphs.
(require racket/string "../text-runs.rkt" "../breaks.rkt" "../number-words.rkt")
(provide (struct-out page) make-page hard-space! soft-space! end-line! block-edge! put-char! start-row! start-cell! page-result
         page-paragraphs (struct-out item))

;; ---- lines ----------------------------------------------------------------------------------------------------------
;; A page is laid out as text while it is read: what stands between two words is known only when the second one comes.

;; breaks: line breaks before the next text, the attributes of the paragraph that each ends, the newest first. line?: the line has text. gap: the style of each space since the last text, the
;; newest first. kept: those that count at a line's end too, up to the last no-break space, as the same list or a tail of it.
;; soft?: the last is one that others run into.
;; prefix: what the next text's line starts with, a list item's bullet, or #f.
;; cell: how many cells the row has so far; row-breaks, row-length: breaks, and the length of the text, where it began.
;; cell-start: the length of the text where the cell began, after its tab, or #f.
;; now: the attributes of a paragraph at the place that is read, or none. attributes: those of the line that is open.
(struct page (runs [breaks #:mutable] [line? #:mutable] [gap #:mutable] [kept #:mutable] [soft? #:mutable]
                   [prefix #:mutable] [cell #:mutable] [row-breaks #:mutable] [row-length #:mutable] [cell-start #:mutable]
                   [now #:mutable] [attributes #:mutable]))
(define (make-page) (page (make-runs) '() #f '() '() #f #f 0 '() 0 #f plain-style plain-style))

(define (no-gap! p)
  (set-page-gap! p '())
  (set-page-kept! p '())
  (set-page-soft?! p #f))
(define (hard-space! p style)
  (unless (page-line? p) (set-page-attributes! p (page-now p)))
  (set-page-gap! p (cons style (page-gap p)))
  (set-page-kept! p (page-gap p))
  (set-page-soft?! p #f))
(define (soft-space! p style)
  (unless (or (page-soft? p) (and (not (page-line? p)) (null? (page-gap p))))
    (set-page-gap! p (cons style (page-gap p)))
    (set-page-soft?! p #t)))
(define (put-spaces! p styles) (for ([style (in-list (reverse styles))]) (runs-char! (page-runs p) #\space style)))
(define (end-line! p)
  (define attributes (if (or (page-line? p) (pair? (page-kept p))) (page-attributes p) (page-now p)))
  (when (page-line? p) (put-spaces! p (page-kept p)))
  (no-gap! p)
  (set-page-line?! p #f)
  (set-page-breaks! p (cons (settled attributes) (page-breaks p))))
(define (put-breaks! p breaks) (for ([attributes (in-list (reverse breaks))]) (runs-char! (page-runs p) #\newline attributes)))
;; Where a block starts or ends: a new line, if there is anything on this one. A no-break space alone makes an empty line, as
;; word processors write one. What starts or ends right after a cell's tab stays on the row's line, but for the row itself.
(define (block-edge! p name)
  (define in-cell? (and (eqv? (page-cell-start p) (runs-length (page-runs p))) (not (member name '("tr" "table")))))
  (if (and (not in-cell?) (or (page-line? p) (pair? (page-kept p)))) (end-line! p) (no-gap! p)))
(define (put-char! p ch style)
  (define r (page-runs p))
  (unless (page-line? p)
    (put-breaks! p (page-breaks p))
    (set-page-breaks! p '())
    (set-page-attributes! p (page-now p))
    (when (page-prefix p)
      (runs-string! r (page-prefix p) plain-style)
      (set-page-prefix! p #f))
    (set-page-line?! p #t))
  (put-spaces! p (page-gap p))
  (no-gap! p)
  (set-page-soft?! p #f)
  (runs-char! r ch style))
(define (start-row! p)
  (block-edge! p "tr")
  (set-page-cell-start! p #f)
  (set-page-cell! p 0)
  (set-page-row-breaks! p (page-breaks p))
  (set-page-row-length! p (runs-length (page-runs p))))
;; A cell's own paragraphs end with a line break that the tab after the cell takes the place of.
(define (start-cell! p)
  (when (> (page-cell p) 0)
    (no-gap! p)
    (set-page-prefix! p #f)
    (unless (page-line? p)
      (set-page-breaks! p (if (= (runs-length (page-runs p)) (page-row-length p)) (page-row-breaks p) '())))
    (put-char! p #\tab plain-style)
    (set-page-cell-start! p (runs-length (page-runs p))))
  (set-page-cell! p (add1 (page-cell p))))
;; The last line needs no line break after it, but for an item, which is one by its break.
(define (page-result p)
  (define r (page-runs p))
  (when (page-line? p) (end-line! p))
  (when (pair? (page-breaks p)) (put-breaks! p (if (hash-has-key? (car (page-breaks p)) 'list-level) (page-breaks p) (cdr (page-breaks p)))))
  (runs-result r))
;; All of the page with a break after its last line. least: how many lines it has at least, 0 or 1.
(define (page-paragraphs p least)
  (when (page-line? p) (end-line! p))
  (when (and (= least 1) (null? (page-breaks p)) (= (runs-length (page-runs p)) 0)) (end-line! p))
  (put-breaks! p (page-breaks p))
  (runs-result (page-runs p)))

;; ---- items ----------------------------------------------------------------------------------------------------------

;; An item of a list as it is read, under 'item in the attributes of the paragraphs that are in it. The first of these is the item, and
;; the others go on with it. said: the item's attributes, but where label, a port, has what another program shows before it. indent:
;; where its text starts, #f for where its level has it, or for one with a label where its paragraph's CSS does. seen: level -> (cons marker number) of the last item with a label.
(struct item (level said label indent seen [used? #:mutable]))
(define (settled attributes)
  (define i (hash-ref attributes 'item #f))
  (cond
    [(not i) attributes]
    [else
     (define-values (level indent) (values (item-level i) (item-indent i)))
     (define plain (for/fold ([a attributes]) ([key (in-list (if (item-label i) '(item indent-first) '(item indent-first indent-start)))]) (hash-remove a key)))
     (define said
       (cond [(item-used? i) (hasheq 'list-marker 'none)]
             [(item-label i) => (lambda (label) (labelled (string-trim (get-output-string label) #px"[\\s\u00a0]+") level (item-seen i)))]
             [else (item-said i)]))
     (set-item-used?! i #t)
     (for/fold ([a (hash-set plain 'list-level level)]) ([(key value) (in-hash (if indent (hash-set said 'indent-start indent) said))])
       (if (paragraph-attribute? key value) (hash-set a key value) a))]))
(define (labelled label level seen)
  (define-values (marker number format) (label->marker label level (hash-ref seen level #f)))
  (for ([l (in-list (hash-keys seen))] #:when (> l level)) (hash-remove! seen l))
  (hash-set! seen level (cons marker number))
  (if number (hasheq 'list-marker marker 'list-start number 'list-format format) (hasheq)))
