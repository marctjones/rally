#lang racket/base
;; What part of a page a text view's paragraphs, tables and links are (rally #766): asked only where they are drawn on a page
;; (drawing/page-structure.rkt). A part goes by its place in the text, so what goes on over a page's end is one part.
;;
;;   (line-parts g f line table cell in)    how one line of the flow f is drawn, or #f where nothing is marked. table: what it is in, with its
;;                             cell, or #f. in: what it stands in, a list of (cons key kind), the outermost first.
;;                             -> a procedure of what is to be drawn, 'marker (an item's number or bullet) or 'text, and a thunk
;;   (line-letters g f line)   what of the letters of a line is a link: (list from to part) of the text. It is called as those are drawn
;;   (draw-links! g f line x y draw)   lets the boxes of the line's links go where they lead. draw: what line-parts gave
(require racket/match "../../base/geom.rkt" "../../base/text-lib.rkt" (submod "../../drawing/gfx.rkt" recording) "../../drawing/page-structure.rkt"
         "../../mechanisms/text-flow.rkt" "../../base/rich-text.rkt")
(provide line-parts line-letters draw-links!)

(define (line-parts g f line table cell in)
  (define m (gfx-marking g))
  (cond
    [(not m) #f]
    [else
     (define t (text-flow-text f))
     (define start (rope-line->offset t (rope-offset->line t (flow-row-start line))))
     (define around
       (append (for/list ([i (in-list in)]) (list (car i) (cdr i)))
               (if cell
                   (let ([head? (< (text-table-cell-row cell) (text-table-heading-rows table))])
                     (list (list (list 'table (text-table-from table)) 'Table)
                           (list (list 'row (text-table-cell-row cell)) 'TR)
                           (list (list 'cell (text-table-cell-from cell)) (if head? 'TH 'TD) (and head? 'column) (text-table-cell-column-span cell) (text-table-cell-row-span cell))))
                   '())))
     (define own (paragraph-path (marking-notes m) f start around))
     ;; an empty line is no paragraph to be read, but an empty cell or item is there
     (define path (append around (if (and (= start (flow-row-start line) (flow-row-end line)) (null? (cdr own))) '() own)))
     (lambda (what thunk)
       (let in ([path path])
         (define last? (or (null? path) (null? (cdr path))))
         (define (draw) (if last? (thunk) (in (cdr path))))
         (match (and (pair? path) (car path))
           [#f (thunk)]
           [(list key kind scope columns rows) (draw-marked! g key kind draw #:scope scope #:columns columns #:rows rows)]
           [(list _ 'LBody) #:when (and last? (eq? what 'marker)) (draw-marked! g 'marker 'Lbl thunk)]
           [(list key kind) (draw-marked! g key kind draw)])))]))

;; What a paragraph is in what it stands in: a heading, a paragraph, or an item of a list, which is in the item over it. A list goes on as long as
;; one item follows another there.
(define (paragraph-path notes f start around)
  (hash-ref! notes (list 'path start around)
    (lambda ()
      (define ps (text-flow-properties f)) (define t (text-flow-text f))
      (define line (rope-offset->line t start))
      (define break (if (< line (rope-line-count t)) (sub1 (rope-line->offset t (add1 line))) (rope-length t)))
      (define heading (and (< start break) (hash-ref (property-set-at ps start) 'heading #f)))
      (define level (and (< break (rope-length t)) (hash-ref (property-set-at ps break) 'list-level #f)))
      (define before (hash-ref notes 'lists #f))      ; (cons around lists): (list level list item), the innermost first
      (cond
        [level
         (define open (let drop ([l (if (and before (equal? (car before) around)) (cdr before) '())]) (if (and (pair? l) (> (car (car l)) level)) (drop (cdr l)) l)))
         (define lists
           (if (and (pair? open) (= level (car (car open)))) (cons (list level (cadr (car open)) start) (cdr open)) (cons (list level start start) open)))
         (hash-set! notes 'lists (cons around lists))
         (define items (apply append (for/list ([l (in-list (reverse lists))]) (list (list (list 'list (cadr l)) 'L) (list (list 'item (caddr l)) 'LI) (list 'body 'LBody)))))
         (if heading (append items (list (list 'heading (heading-kind heading)))) items)]
        [else
         (hash-remove! notes 'lists)
         (list (list (list 'paragraph start) (if heading (heading-kind heading) 'P)))]))))
(define (heading-kind n) (case n [(1) 'H1] [(2) 'H2] [(3) 'H3] [(4) 'H4] [(5) 'H5] [else 'H6]))

;; ---- links ----------------------------------------------------------------------------------------------

;; Where a program that opens a PDF may be sent: no script, and no file of the one who made it.
(define (address? v) (and (string? v) (regexp-match? #px"^(?i:https?|mailto|tel|ftp):" v)))
(define (links-in f line)
  (define-values (from to) (values (flow-row-start line) (flow-row-end line)))
  (sort (for/list ([r (in-list (property-set-in (text-flow-properties f) from to))] #:when (and (eq? (caddr r) 'link) (address? (cadddr r)))) r) < #:key car))
(define (link-part m link) (marking-part! m (list 'link (car link)) 'Link))
(define (line-letters g f line)
  (define m (gfx-marking g))
  (define links (for/list ([l (in-list (links-in f line))]) (list (max (car l) (flow-row-start line)) (min (cadr l) (flow-row-end line)) (link-part m l))))
  ;; A bookmark takes a heading's own letters before those of the parts in it, so where a heading holds a link the rest is in parts as well.
  (define (rest from links)
    (define to (if (null? links) (flow-row-end line) (caar links)))
    (append (if (< from to) (list (list from to (marking-part! m (list 'span from) 'Span))) '())
            (if (null? links) '() (cons (car links) (rest (cadar links) (cdr links))))))
  (if (and (pair? links) (hash-ref (property-set-at (text-flow-properties f) (flow-row-start line)) 'heading #f)) (rest (flow-row-start line) links) links))
(define (draw-links! g f line x y draw)
  (define links (links-in f line))
  (unless (null? links)
    (draw 'text
      (lambda ()
        (for* ([l (in-list links)] [s (in-list (flow-spans f line (max (car l) (flow-row-start line)) (min (cadr l) (flow-row-end line))))])
          (draw-as! g (link-part (gfx-marking g) l)
                    (lambda () (draw-link! g (+ x (car s)) (+ y (flow-row-space-before line)) (max 0 (cdr s)) (flow-row-line-height line) (cadddr l)))))))))
