#lang racket/base
;; Grid sources and selections (layer 2; design §11 and §12 M7, "the data grid"): the data protocol a
;; grid view reads, and the values it reports. Like an item source (item-source.rkt), a grid source
;; says what the cells are and holds no view state: the view keeps the scroll, the selection and the
;; column widths, and asks the source only for the cells in view, so a million rows cost what thirty
;; do. The source's procedures read the application's data as it is now. A source whose data changes says so
;; as items do (items.rkt): its #:revision is a signal that changes when the data did, and every view over the
;; source follows it. A grid is positional: a cell is (row, column) and a selection stays at its indexes when
;; rows come and go, so a source has no keys and tells no finer change (rally #110).
;;
;;   (grid-source #:rows (-> n) #:columns (-> n) #:cell (row col -> string)
;;                #:column-label (col -> string)       default A, B, ... Z, AA, AB, ... (column-letters)
;;                #:row-label (row -> string)          default 1, 2, 3, ...
;;                #:cell-kind (row col -> kind)        'plain, 'header (a header row's cell, drawn in a
;;                                                     medium weight), 'row-header (shaded like a header)
;;                                                     or 'section (a full-width band)
;;                #:align (row col -> 'start, 'center or 'end)
;;                #:editable? (row col -> boolean)
;;                #:presents (row col -> value)        the value a cell stands for, opaque to Rally; default #f
;;                #:revision signal)                   changes when the data did; none for data that never changes
;;   (items-grid-source items #:columns n #:cell (item col -> string) ...)
;;                                              a source whose rows are items (a mutable-items, an items-filter,
;;                                              an items-sort ...), with their revision; the other procedures
;;                                              take the row's item where grid-source's take its index
;;   (vector-grid-source rows #:header-rows 0)  a source over a vector (or list) of vectors (or lists)
;;                                              of strings, for tests, examples and small tables
;;
;;   (grid-range top left bottom right)        inclusive, top <= bottom and left <= right
;;   (grid-selection row column end-row end-column)
;;       the active cell (row, column), which typing edits and Shift-arrows keep, and the corner the
;;       Shift-arrows move (end-row, end-column): Excel's and Numbers' model. The range is the
;;       rectangle the two span.
;;   (cell-selection row column)               one cell, active
;;   (grid-selection-range sel)  (grid-selection-contains? sel row col)  (grid-range-contains? r row col)
;;   (grid-range-cells r)  (grid-range-count r)
;;   (cell-edit range text)                    what an edit asks: put text in every cell of range
;;
;; Selections and edits are immutable data, so a view reports them and an application matches on them.
(require racket/contract/base racket/function "items.rkt" (only-in "signal.rkt" signal?))

(define kind/c (or/c 'plain 'header 'row-header 'section))
(define align/c (or/c 'start 'center 'end))
(define index/c exact-nonnegative-integer?)

(provide
 kind/c align/c
 ;; Checked where they are made, by the structs' guards: a grid reads their fields for every cell it paints, and a
 ;; contract on each read cost two thirds of a frame (rally #110).
 (struct-out grid-range) (struct-out grid-selection) (struct-out cell-edit)
 (contract-out
  [grid-source (->* (#:rows (-> index/c) #:columns (-> index/c) #:cell (-> index/c index/c string?))
                    (#:column-label (-> index/c string?) #:row-label (-> index/c string?)
                     #:cell-kind (-> index/c index/c kind/c) #:align (-> index/c index/c align/c)
                     #:editable? (-> index/c index/c any/c) #:presents (-> index/c index/c any/c)
                     #:revision (or/c #f signal?))
                    grid-source?)]
  [items-grid-source (->* (items? #:columns (or/c index/c (-> index/c)) #:cell (-> any/c index/c string?))
                          (#:column-label (-> index/c string?) #:row-label (-> index/c string?)
                           #:cell-kind (-> any/c index/c kind/c) #:align (-> any/c index/c align/c)
                           #:editable? (-> any/c index/c any/c) #:presents (-> any/c index/c any/c))
                          grid-source?)]
  [grid-source-revision (-> grid-source? (or/c #f signal?))]
  [vector-grid-source (->* ((or/c vector? list?)) (#:header-rows index/c) grid-source?)]
  [grid-source? (-> any/c boolean?)]
  [grid-source-rows (-> grid-source? index/c)]
  [grid-source-columns (-> grid-source? index/c)]
  [grid-source-cell (-> grid-source? index/c index/c string?)]
  [grid-source-column-label (-> grid-source? index/c string?)]
  [grid-source-row-label (-> grid-source? index/c string?)]
  [grid-source-cell-kind (-> grid-source? index/c index/c kind/c)]
  [grid-source-align (-> grid-source? index/c index/c align/c)]
  [grid-source-editable? (-> grid-source? index/c index/c boolean?)]
  [grid-source-presents (-> grid-source? index/c index/c any/c)]
  [column-letters (-> index/c string?)]
  [cell-selection (-> index/c index/c grid-selection?)]
  [grid-selection-range (-> grid-selection? grid-range?)]
  [grid-selection-contains? (-> grid-selection? index/c index/c boolean?)]
  [grid-selection-single? (-> grid-selection? boolean?)]
  [grid-range-contains? (-> grid-range? index/c index/c boolean?)]
  [grid-range-count (-> grid-range? exact-positive-integer?)]
  [grid-range-cells (-> grid-range? (listof (cons/c index/c index/c)))]
  [grid-selection-clamp (-> grid-selection? index/c index/c (or/c #f grid-selection?))]))

;; ---- sources --------------------------------------------------------------------------------------

(struct grid-source (rows* columns* cell* column-label* row-label* kind* align* editable* presents* revision)
  #:name grid-source-struct #:constructor-name grid-source*)

;; A, B, ... Z, AA, AB, ... as a spreadsheet names its columns.
(define (column-letters i)
  (let loop ([n i] [acc '()])
    (define acc* (cons (integer->char (+ 65 (remainder n 26))) acc))
    (if (< n 26) (list->string acc*) (loop (sub1 (quotient n 26)) acc*))))

(define (grid-source #:rows rows #:columns columns #:cell cell
                     #:column-label [column-label column-letters]
                     #:row-label [row-label (lambda (r) (number->string (add1 r)))]
                     #:cell-kind [kind (const 'plain)] #:align [align (const 'start)]
                     #:editable? [editable? (const #t)] #:presents [presents (const #f)]
                     #:revision [revision #f])
  (grid-source* rows columns cell column-label row-label kind align editable? presents revision))

;; Rows that are items: what a list reads (items.rkt), under a grid. The selection stays at its indexes when the
;; items are sorted or filtered, as in any grid.
(define (items-grid-source xs #:columns columns #:cell cell
                           #:column-label [column-label column-letters]
                           #:row-label [row-label (lambda (r) (number->string (add1 r)))]
                           #:cell-kind [kind (const 'plain)] #:align [align (const 'start)]
                           #:editable? [editable? (const #t)] #:presents [presents (const #f)])
  (define ((of-item f) r c) (f (items-ref xs r) c))
  (grid-source #:rows (lambda () (items-count xs)) #:columns (if (procedure? columns) columns (lambda () columns))
               #:cell (of-item cell) #:column-label column-label #:row-label row-label
               #:cell-kind (of-item kind) #:align (of-item align) #:editable? (of-item editable?)
               #:presents (of-item presents) #:revision (items-revision xs)))

(define (grid-source-rows s) ((grid-source-rows* s)))
(define (grid-source-columns s) ((grid-source-columns* s)))
(define (grid-source-cell s r c) ((grid-source-cell* s) r c))
(define (grid-source-column-label s c) ((grid-source-column-label* s) c))
(define (grid-source-row-label s r) ((grid-source-row-label* s) r))
(define (grid-source-cell-kind s r c) ((grid-source-kind* s) r c))
(define (grid-source-align s r c) ((grid-source-align* s) r c))
(define (grid-source-editable? s r c) (and ((grid-source-editable* s) r c) #t))
(define (grid-source-presents s r c) ((grid-source-presents* s) r c))

;; Rows of strings; a short row reads as empty cells, so ragged tables need no padding.
(define (vector-grid-source rows #:header-rows [header-rows 0])
  (define rv (for/vector ([r rows]) (if (vector? r) r (list->vector r))))
  (define ncols (for/fold ([m 0]) ([r (in-vector rv)]) (max m (vector-length r))))
  (grid-source #:rows (lambda () (vector-length rv)) #:columns (lambda () ncols)
               #:cell (lambda (r c) (let ([row (vector-ref rv r)]) (if (< c (vector-length row)) (vector-ref row c) "")))
               #:cell-kind (lambda (r c) (if (< r header-rows) 'header 'plain))))

;; ---- selections -----------------------------------------------------------------------------------

(define (check-indexes! name . labelled)
  (let loop ([l labelled])
    (unless (null? l)
      (unless (exact-nonnegative-integer? (cadr l))
        (raise-argument-error name (format "exact-nonnegative-integer? for ~a" (car l)) (cadr l)))
      (loop (cddr l)))))
;; A range's top and left are not past its bottom and right; a selection's corner may be on either side of its
;; active cell.
(struct grid-range (top left bottom right) #:transparent
  #:guard (lambda (top left bottom right name)
            (check-indexes! name "top" top "left" left "bottom" bottom "right" right)
            (unless (and (<= top bottom) (<= left right))
              (raise-arguments-error name "a range's top and left are not past its bottom and right"
                                     "top" top "left" left "bottom" bottom "right" right))
            (values top left bottom right)))
(struct grid-selection (row column end-row end-column) #:transparent
  #:guard (lambda (row column end-row end-column name)
            (check-indexes! name "row" row "column" column "end-row" end-row "end-column" end-column)
            (values row column end-row end-column)))
(struct cell-edit (range text) #:transparent
  #:guard (lambda (range text name)
            (unless (grid-range? range) (raise-argument-error name "grid-range?" range))
            (unless (string? text) (raise-argument-error name "string?" text))
            (values range text)))

(define (cell-selection r c) (grid-selection r c r c))
(define (grid-selection-range s)
  (match-selection s (lambda (r c er ec) (grid-range (min r er) (min c ec) (max r er) (max c ec)))))
(define (match-selection s f)
  (f (grid-selection-row s) (grid-selection-column s) (grid-selection-end-row s) (grid-selection-end-column s)))
(define (grid-range-contains? g r c)
  (and (<= (grid-range-top g) r (grid-range-bottom g)) (<= (grid-range-left g) c (grid-range-right g))))
(define (grid-selection-contains? s r c) (grid-range-contains? (grid-selection-range s) r c))
(define (grid-selection-single? s)
  (and (= (grid-selection-row s) (grid-selection-end-row s)) (= (grid-selection-column s) (grid-selection-end-column s))))
(define (grid-range-count g)
  (* (add1 (- (grid-range-bottom g) (grid-range-top g))) (add1 (- (grid-range-right g) (grid-range-left g)))))
(define (grid-range-cells g)
  (for*/list ([r (in-range (grid-range-top g) (add1 (grid-range-bottom g)))]
              [c (in-range (grid-range-left g) (add1 (grid-range-right g)))])
    (cons r c)))

;; The selection inside a table of nrows by ncols, or #f when the table has no cells: a table that
;; shrank under a selection keeps the part that still exists.
(define (grid-selection-clamp s nrows ncols)
  (and (positive? nrows) (positive? ncols)
       (match-selection s (lambda (r c er ec)
                            (define (rr x) (min x (sub1 nrows))) (define (cc x) (min x (sub1 ncols)))
                            (grid-selection (rr r) (cc c) (rr er) (cc ec))))))

(module+ test
  (require rackunit)
  (check-equal? (map column-letters '(0 1 25 26 27 51 52 701 702)) '("A" "B" "Z" "AA" "AB" "AZ" "BA" "ZZ" "AAA"))
  (define s (grid-selection 3 4 1 6))
  (check-equal? (grid-selection-range s) (grid-range 1 4 3 6))
  (check-true (grid-selection-contains? s 2 5))
  (check-false (grid-selection-contains? s 0 5))
  (check-equal? (grid-range-count (grid-selection-range s)) 9)
  (check-equal? (grid-range-cells (grid-range 0 0 1 1)) '((0 . 0) (0 . 1) (1 . 0) (1 . 1)))
  (check-equal? (grid-selection-clamp s 2 5) (grid-selection 1 4 1 4))
  (check-false (grid-selection-clamp s 0 5))
  (define v (vector-grid-source '(("a" "b") ("c")) #:header-rows 1))
  (check-equal? (list (grid-source-rows v) (grid-source-columns v)) '(2 2))
  (check-equal? (grid-source-cell v 1 1) "" "a short row reads as empty cells")
  (check-equal? (grid-source-cell-kind v 0 0) 'header)
  (check-equal? (grid-source-row-label v 0) "1"))
