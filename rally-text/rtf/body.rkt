#lang racket/base
;; What is read of the text so far: its characters, and the table and the row that are open.
(require "../text-runs.rkt" "../table-text.rkt"
         "tables.rkt")
(provide (struct-out body) new-body open-table! close-cell! close-row! body-char! next-edge! edge! body-result)

;; ---- reading: the text and its tables ---------------------------------------------------------------------------------

;; Where the characters go: the text between two tables, or a cell's.
;; too-large: #f to read tables as lines, else what to call when there is more in them than may be. It does not return.
;; runs: what is read. line-open?: it has something after its last line break. pieces: the styled texts before it.
;; rows: those of the table that is read, or #f; size: how many cells it has, those that only an edge tells of too.
;; cells, edges: of the row that is read. below?, beside?, fill: what is said of the edge that comes next. Each list has its last first.
(struct body (too-large runs line-open? pieces rows size cells edges below? beside? fill) #:mutable)
(define (new-body too-large) (body too-large (make-runs) #f '() #f 0 '() '() #f #f #f))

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
    (set-body-rows! b (cons (row-text (reverse cells) (reverse edges)) (body-rows b))))
  (set-body-cells! b '()))
(define (close-table! b attributes)
  (when (or (pair? (body-cells b)) (> (runs-length (body-runs b)) 0)) (close-row! b attributes))
  (when (pair? (body-rows b))
    (define-values (cells widths) (rows->cells (reverse (body-rows b))))
    (body-piece! b (cells->table cells widths)))
  (set-body-rows! b #f)
  (body-new-text! b))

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
  (set-body-fill! b #f))
(define (edge! b right)
  (when (body-too-large b)
    (when (>= (length (body-edges b)) column-limit) ((body-too-large b)))
    (set-body-edges! b (cons (edge (max -100000 (min 100000 right)) (body-below? b) (body-beside? b) (body-fill b)) (body-edges b))))
  (next-edge! b))

;; All that was read, or #f when it is past a limit.
(define (body-result b attributes)
  (when (body-rows b) (close-table! b attributes))
  (define last-piece (runs-result (body-runs b)))
  (if (null? (body-pieces b)) last-piece (and last-piece (pieces-result (reverse (cons last-piece (body-pieces b)))))))
