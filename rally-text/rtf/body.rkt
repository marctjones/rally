#lang racket/base
;; What is read of the text so far: its characters, and the table and the row that are open.
(require "../text-runs.rkt" "../table-text.rkt"
         "tables.rkt" "units.rkt" (only-in "group.rkt" shown-ink) (only-in "../table-look.rkt" make-line))
(provide (struct-out body) cell-fill! cell-line-word! cell-word! row-word! new-body open-table! close-cell! close-row! body-char! next-edge! edge! body-result)

;; ---- reading: the text and its tables ---------------------------------------------------------------------------------

;; Where the characters go: the text between two tables, or a cell's.
;; too-large: #f to read tables as lines, else what to call when there is more in them than may be. It does not return.
;; runs: what is read. line-open?: it has something after its last line break. pieces: the styled texts before it.
;; rows: those of the table that is read, or #f; size: how many cells it has, those that only an edge tells of too.
;; cells, edges: of the row that is read. below?, beside?, look: what is said of the edge that comes next. Each list has its last first.
;; side: the side of that cell whose line is being told, or #f. margins, heading?: of the row, a hash of its sides, and whether it stands again on each page.
;; said: what else is said of the row (row-text), and 'gap, the margin at both sides of its cells in twips. own: the margins that the next edge's cell says.
(struct body (too-large runs line-open? pieces rows size cells edges below? beside? look side margins heading? said own) #:mutable)
(define (new-body too-large) (body too-large (make-runs) #f '() #f 0 '() '() #f #f (hasheq) #f (hasheq) #f (hasheq) (hasheq)))
;; A line as it is read: a width, that of each part of a double one, a color and a kind, #f for what isn't known yet.
(struct line-read (width ink kind))
(define (line-made l)
  (define double? (eq? (line-read-kind l) 'double))
  (make-line (let ([w (or (line-read-width l) 1)]) (length-value (if double? (* 3 w) w))) (shown-ink (line-read-ink l)) (or (line-read-kind l) 'solid)))

(define (body-new-text! b)
  (set-body-runs! b (make-runs))
  (set-body-line-open?! b #f))
(define (body-piece! b st) (set-body-pieces! b (cons (or st ((body-too-large b))) (body-pieces b))))
(define (body-count! b n)
  (set-body-size! b (+ (body-size b) n))
  (when (> (body-size b) cell-limit) ((body-too-large b))))

(define (open-table! b attributes)
  (unless (body-rows b)
    (when (body-line-open? b) (runs-char! (body-runs b) #\newline attributes))
    (body-piece! b (runs-result (body-runs b)))
    (body-new-text! b)
    (set-body-rows! b '())
    (set-body-size! b 0)))
(define (close-cell! b attributes)
  (runs-char! (body-runs b) #\newline attributes)
  (set-body-cells! b (cons (or (runs-result (body-runs b)) ((body-too-large b))) (body-cells b)))
  (body-count! b 1)
  (body-new-text! b))
(define (close-row! b attributes)
  (when (> (runs-length (body-runs b)) 0) (close-cell! b attributes))
  (define-values (cells edges) (values (body-cells b) (body-edges b)))
  (when (or (pair? cells) (pair? edges))
    (body-count! b (max 0 (- (length edges) (length cells))))
    (set-body-rows! b (cons (row-text (reverse cells) (reverse edges) (body-heading? b) (body-said b)) (body-rows b))))
  (set-body-cells! b '()))
(define (close-table! b attributes)
  (when (or (pair? (body-cells b)) (> (runs-length (body-runs b)) 0)) (close-row! b attributes))
  (when (pair? (body-rows b))
    (define rows (reverse (body-rows b)))
    (define-values (cells widths) (rows->cells rows))
    (define heading-rows (for/sum ([r (in-list rows)]) #:break (not (row-text-heading? r)) 1))
    (body-piece! b (cells->table cells widths #:heading-rows (if (< heading-rows (length rows)) heading-rows 0)
                                 #:heights (for/list ([r (in-list rows)])
                                             (define h (hash-ref (row-text-said r) 'height 0))
                                             (cond [(> h 0) h] [(< h 0) (list 'exactly (- h))] [else #f]))
                                 #:more (place-of (row-text-said (car rows))))))
  (set-body-rows! b #f)
  (body-new-text! b))

;; Where a table is, by what its first row says. One that starts before the text by as much as its cells have for a margin is where word processors
;; put any, so that the words are under one another.
(define (place-of said)
  (define left (hash-ref said 'left 0))
  (cond [(hash-ref said 'align #f) => (lambda (align) (list (cons 'table-align align)))]
        [(or (< (abs left) twips) (< (abs (+ left (hash-ref said 'gap 0))) twips)) '()]
        [else (list (cons 'table-indent (length-value (/ left twips))))]))

;; A character of the text, after as many tabs, in a group with these attributes: into a cell, or after the table that was read.
(define (body-char! b ch tabs style attributes in-table?)
  (when (body-too-large b)
    (cond [in-table? (open-table! b attributes)]
          [(body-rows b) (close-table! b attributes)]))
  (set-body-line-open?! b (not (char=? ch #\newline)))
  (runs-string! (body-runs b) (make-string tabs #\tab) plain-style)
  (runs-char! (body-runs b) ch style))

;; What a word says of the row's edges. color: what \clcbpat's number stands for.
(define (next-edge! b)
  (set-body-below?! b #f)
  (set-body-beside?! b #f)
  (set-body-look! b (hasheq))
  (set-body-own! b (hasheq))
  (set-body-side! b #f))
(define (cell-fill! b color) (when color (set-body-look! b (hash-set (body-look b) 'fill color))))
;; What a word says of the row: \trowd begins it, and the others come before its first edge.
(define (row-word! b word num)
  (define (say! key value) (set-body-said! b (hash-set (body-said b) key value)))
  (case word
    [("trrh") (say! 'height (length-value (/ (or num 0) twips)))]
    [("trleft") (say! 'left (max -100000 (min 100000 (or num 0))))]
    [("trgaph") (say! 'gap (or num 0))]
    [("trqc") (say! 'align 'center)]
    [("trqr") (say! 'align 'end)]
    [("trowd") (set-body-edges! b '()) (set-body-margins! b (hasheq)) (set-body-heading?! b #f) (set-body-said! b (hasheq)) (next-edge! b)]
    [("trhdr") (set-body-heading?! b #t)]
    [else (define at (case word [("trpaddt") 0] [("trpaddr") 1] [("trpaddb") 2] [else 3]))
          (set-body-margins! b (hash-set (body-margins b) at (length-value (/ (max 0 (or num 0)) twips))))]))
;; What a word says of the cell of the next edge. The words for its margins at the top and the left have changed places: Word reads and writes them
;; so, against its own description, and other programs do as Word does.
(define (cell-word! b word num)
  (case word
    [("clvertalc") (set-body-look! b (hash-set (body-look b) 'vertical-align 'center))]
    [("clvertalb") (set-body-look! b (hash-set (body-look b) 'vertical-align 'bottom))]
    [("clvertalt") (void)]
    [else (define at (case word [("clpadl") 0] [("clpadr") 1] [("clpadb") 2] [else 3]))
          (set-body-own! b (hash-set (body-own b) at (length-value (/ (max 0 (or num 0)) twips))))]))
;; What a word says of the line at a side of the cell. color: a procedure that gives what \brdrcf's number stands for.
(define (cell-line-word! b word num color)
  (define side (body-side b))
  (define (line! proc)     ; proc: of the line so far -> a line-read, or #f for none
    (when side
      (define old (hash-ref (body-look b) side 'none))
      (set-body-look! b (hash-set (body-look b) side (or (proc (if (line-read? old) old (line-read #f #f #f))) 'none)))))
  (case word
    [("clbrdrt" "clbrdrr" "clbrdrb" "clbrdrl")
     (define next (case word [("clbrdrt") 'cell-top] [("clbrdrr") 'cell-end] [("clbrdrb") 'cell-bottom] [else 'cell-start]))
     (set-body-side! b next)
     (set-body-look! b (hash-set (body-look b) next 'none))]
    [("trbrdrt" "trbrdrl" "trbrdrb" "trbrdrr" "trbrdrh" "trbrdrv" "brdrt" "brdrr" "brdrb" "brdrl" "box" "pard" "clcbpat") (set-body-side! b #f)]
    [("brdrs" "brdrth" "brdrdb" "brdrdot" "brdrdash" "brdrhair" "brdrdashsm" "brdrtriple")      (define kind (case word [("brdrdb") 'double] [("brdrdash" "brdrdashsm") 'dashed] [("brdrdot") 'dotted] [else 'solid]))
     (line! (lambda (l) (struct-copy line-read l [kind kind])))]
    [("brdrw") (line! (lambda (l) (let ([n (length-value (/ (or num 0) twips))]) (and (> n 0) (struct-copy line-read l [width n])))))]
    [("brdrcf") (line! (lambda (l) (and (or (line-read-width l) (line-read-kind l)) (struct-copy line-read l [ink (color)]))))]
    [("brdrnone" "brdrnil" "brdrtbl") (line! (lambda (_l) #f))]
    [else (void)]))
(define (edge! b right)
  (when (body-too-large b)
    (when (>= (length (body-edges b)) column-limit) ((body-too-large b)))
    (set-body-edges! b (cons (edge (max -100000 (min 100000 right)) (body-below? b) (body-beside? b) (look-with-margins b)) (body-edges b))))
  (next-edge! b))

;; a side that a row says nothing of has no margin, once it says something of another; and one that a cell says nothing of has the row's
(define (look-with-margins b)
  (define look (for/hasheq ([(key value) (in-hash (body-look b))]) (values key (if (line-read? value) (line-made value) value))))
  (define-values (said own) (values (body-margins b) (body-own b)))
  (define gap (length-value (/ (max 0 (hash-ref (body-said b) 'gap 0)) twips)))
  (cond [(and (hash-empty? said) (hash-empty? own)) look]
        [else (hash-set look 'margins (for/list ([side (in-range 4)] [usual (in-list (if (hash-empty? said) (list 0 gap 0 gap) '(0 0 0 0)))])
                                        (hash-ref own side (lambda () (hash-ref said side usual)))))]))

;; All that was read, or #f when it is past a limit.
(define (body-result b attributes)
  (when (body-rows b) (close-table! b attributes))
  (define last-piece (runs-result (body-runs b)))
  (if (null? (body-pieces b)) last-piece (and last-piece (pieces-result (reverse (cons last-piece (body-pieces b)))))))
