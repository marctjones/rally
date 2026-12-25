#lang racket/base
;; Text that is wider than its cell and runs over the empty ones beside it (rally #485).
;; The source's #:overflow? says which cells' text may. It goes on in the direction it is aligned to, up to the next cell that is not
;; empty or the table's edge, and is shortened there. The cells it covers stay cells: only their grid lines go where the text is.
;; A merged cell takes no part, a cell whose text is still to come and the one being edited count as not empty, and wrapped text stays in its cell.
;;
;; A row's text may come from a cell that is out of view, so the row is read on from the view's edge to the next cell that is not empty,
;; `reach` columns at most. What was found is kept until the data is another.
(require "../../mechanisms/grid-source.rkt" (only-in "../../drawing/look.rkt" text-width) "../../paint-kit/base.rkt"
         "state.rkt" "table.rkt" "merges.rkt" "styled.rkt")
(provide overflows? (struct-out run) row-runs)

(define reach 100)
(define (overflows? el) (any-overflow? (src el)))

;; The text of a cell of the row that goes over the cell's edge: it is drawn as the text of a cell at x that is w wide.
(struct run (column x w align) #:authentic)

;; What is known of a row: its merged ranges, and for a cell the next one after it, and before it, that is not empty.
(struct beside (merges after before) #:authentic)
(define (beside-of el r)
  (define key (cons (data-now el) (ncols el)))
  (define kept (grid-state-beside (state el)))
  (define rows
    (cond [(and kept (equal? (car kept) key)) (cdr kept)]
          [else (define rows (make-hasheqv)) (set-grid-state-beside! (state el) (cons key rows)) rows]))
  (when (> (hash-count rows) 2000) (hash-clear! rows))
  (hash-ref! rows r (lambda () (beside (row-merges el r) (make-hasheqv) (make-hasheqv)))))
(define (free? el r c b)
  (and (string=? (grid-view-text-at el r c) "") (not (merge-of (beside-merges b) r c)) (not (grid-source-loading? (src el) r c))))
;; The column of the next cell from c that is not empty, way 1 to the right or -1 to the left; or the one where the search ended,
;; which is -1 or the number of columns at the table's edge.
(define (next-full el r c way b)
  (define stop (if (= way 1) (min (ncols el) (+ c reach)) (max -1 (- c reach))))
  (hash-ref! (if (= way 1) (beside-after b) (beside-before b)) c
             (lambda ()
               (let loop ([k (+ c way)]) (if (or (= k stop) (not (free? el r k b))) k (loop (+ k way)))))))

;; The runs that show in row r among columns, a part of those in view: a list of (column . x). editing: the column being edited in the row, or #f.
(define (row-runs el r columns editing)
  (cond
    [(new-row? el r) '()]
    [else
     (define b (beside-of el r))
     (define n (ncols el))
     ;; the cell out of view whose text may come into it, from the first or the last column in view when that is empty
     (define (from-outside p way)
       (define c (car p))
       (define k (and (free? el r c b) (next-full el r c way b)))
       (if (and k (< -1 k n) (not (assv k columns)))
           (list (cons k (+ (cdr p) (- (columns-before el k) (columns-before el c)))))
           '()))
     (for*/list ([ps (in-list (list columns (from-outside (car columns) -1) (from-outside (last-of columns) 1)))]
                 [p (in-list ps)]
                 [found (in-value (run-of el r (car p) (cdr p) b editing))]
                 #:when found)
       found)]))
(define (last-of l) (if (null? (cdr l)) (car l) (last-of (cdr l))))

;; The run of the cell at x, or #f when its text stays in it.
(define (run-of el r c x b editing)
  (define st (style-at el r c))
  (define text (if (and (not (eqv? c editing)) (not (and st (cell-style-wrap? st))) (grid-source-overflow? (src el) r c) (not (merge-of (beside-merges b) r c)))
                   (display-text (grid-view-text-at el r c))
                   ""))
  (cond
    [(string=? text "") #f]
    [else
     (define cw (col-w el c))
     (define font (cell-font el r c st))
     (define align (align-at el r c))
     (define (fits? room) (< (- (text-width text room font) room) 1))
     (cond
       [(fits? (- cw (* 2 pad))) #f]
       [else
        ;; where the text may go, from left to right
        (define left
          (if (eq? align 'start)
              x
              (let* ([k (next-full el r c -1 b)] [k (if (and editing (< k editing c)) editing k)])
                (- x (- (columns-before el c) (columns-before el (add1 k)))))))
        (define right
          (if (eq? align 'end)
              (+ x cw)
              (let* ([k (next-full el r c 1 b)] [k (if (and editing (< c editing k)) editing k)])
                (+ x (- (columns-before el k) (columns-before el c))))))
        (define room (- right left (* 2 pad)))
        (define w (+ (min room (text-width text room font)) (* 2 pad)))
        (cond
          [(= (- right left) cw) #f]
          [else
           ;; in the middle of its cell, as far as that leaves it between what is on either side
           (define at (case align [(start) x] [(end) (- right w)] [else (max left (min (- right w) (+ x (/ (- cw w) 2))))]))
           (run c at w (if (eq? align 'end) 'end 'start))])])]))
