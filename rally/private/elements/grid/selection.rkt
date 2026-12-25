#lang racket/base
;; The selected cells and the active one, and what moves them.
(require racket/match racket/list "../../tree/element.rkt" "../../mechanisms/grid-source.rkt" "state.rkt" "table.rkt" "merges.rkt" "geometry.rkt"
         "scroll.rkt")
(provide grid-view-selection grid-view-selected-range selected-range current grid-view-active-cell select! move! go-to! select-all! whole-columns?
  grid-view-select!)

;; The selection, inside the table as it is now (a table that shrank keeps what still exists).
(define (grid-view-selection el)
  (define s (property el 'selection))
  (and s (within el s)))
;; The cells that are selected: from the active cell to the other end, grown until it cuts no merged cell. Kept, since of whole
;; columns the source is asked about all the rows.
(define (grid-view-selected-range el) (let ([s (grid-view-selection el)]) (and s (selected-range el s))))
(define (selected-range el s)
  (define range (grid-selection-range s))
  (define last-r (last-row el)) (define last-c (max 0 (sub1 (ncols el))))
  (cond
    [(or (not (merges? el)) (new-row? el (grid-range-top range)) (equal? range (grid-range 0 0 last-r last-c))) range]
    [else
     (define key (cons (data-now el) range))
     (define kept (grid-state-grown (state el)))
     (cond [(and kept (equal? (car kept) key)) (cdr kept)]
           [else
            (define g (grid-source-whole-range (src el) range))
            (define grown (struct-copy grid-range g [bottom (min last-r (grid-range-bottom g))] [right (min last-c (grid-range-right g))]))
            (set-grid-state-grown! (state el) (cons key grown))
            grown])]))
;; s inside the table; the line for a new row is in no range but its own cell's.
(define (within el s0)
  (define s (grid-selection-clamp s0 (nrows el) (ncols el)))
  (define last-r (sub1 (data-rows el)))
  (define (new? r) (new-row? el r))
  (cond [(not s) #f]
        [(and (new? (grid-selection-row s)) (new? (grid-selection-end-row s))) (cell-selection (grid-selection-row s) (grid-selection-column s))]
        [(or (new? (grid-selection-row s)) (new? (grid-selection-end-row s)))
         (from-merged el (struct-copy grid-selection s [row (min last-r (grid-selection-row s))] [end-row (min last-r (grid-selection-end-row s))]))]
        [else (from-merged el s)]))
;; s with a merged cell that its active cell is in as the active one.
(define (from-merged el s)
  (match-define (grid-selection r c end-r end-c) s)
  (define m (merged el r c))
  (cond [(not m) s]
        [(grid-range-contains? m end-r end-c) (cell-selection (grid-range-top m) (grid-range-left m))]
        [else (grid-selection (grid-range-top m) (grid-range-left m) end-r end-c)]))
(define (current el)
  (or (grid-view-selection el)
      (and (positive? (nrows el)) (positive? (ncols el)) (from-merged el (cell-selection (frozen-or-0 el) 0)))))
;; The cell typing would edit: the selection's active cell, or the first cell when there is none.
(define (grid-view-active-cell el)
  (define s (current el))
  (and s (cons (grid-selection-row s) (grid-selection-column s))))
(define (frozen-or-0 el) (if (< (frozen el) (nrows el)) (frozen el) 0))

(define (select! el s0 #:scroll-to [at 'end])
  (define s (or (within el s0) s0))
  (set-grid-state-lane! (state el) #f)
  (unless (equal? s (grid-view-selection el))
    (set-uncontrolled! el 'selection s)
    (invalidate! el '(paint accessibility))
    (run-callback! el 'on-select s))
  (if (eq? at 'end)
      (grid-view-scroll-to! el (grid-selection-end-row s) (grid-selection-end-column s))
      (grid-view-scroll-to! el (grid-selection-row s) (grid-selection-column s))))

;; From (r, c) by (dr, dc), or to the edge of the data along that direction (edge?): from a filled
;; cell whose neighbour is filled, the last filled cell of the run; otherwise the next filled cell,
;; or the table's edge. here: the text of the cell it starts in, which for a merged one is not at (r, c).
(define (step el r c dr dc edge? [here (grid-view-text-at el r c)])
  (cond
    [(not edge?) (values (clamp-r el (+ r dr)) (clamp-c el (+ c dc)))]
    [else
     (define (in? r c) (and (< -1 r (data-rows el)) (< -1 c (ncols el))))
     (define (filled? r c) (not (string=? (grid-view-text-at el r c) "")))
     (define-values (nr nc) (values (+ r dr) (+ c dc)))
     (cond
       [(not (in? nr nc)) (values r c)]
       [(and (not (string=? here "")) (filled? nr nc))
        (let loop ([r nr] [c nc])
          (if (and (in? (+ r dr) (+ c dc)) (filled? (+ r dr) (+ c dc))) (loop (+ r dr) (+ c dc)) (values r c)))]
       [else
        (let loop ([r nr] [c nc])
          (if (or (filled? r c) (not (in? (+ r dr) (+ c dc)))) (values r c) (loop (+ r dr) (+ c dc))))])]))

;; A move out of a merged cell starts from its far side, in the row or column that it was come into by: the lane, the place that
;; the move into it was to, kept until something else is selected.
(define (move! el dr dc #:extend? [extend? #f] #:edge? [edge? #f])
  (define s (current el))
  (when s
    (match-define (grid-selection r c _ _) s)
    (cond
      [extend?
       (define-values (from-r from-c) (extend-from el s dr dc))
       (define-values (to-r to-c) (step el from-r from-c dr dc edge?))
       (select! el (grid-selection r c to-r to-c))]
      [else
       (define m (merged el r c))
       (define lane (let ([l (grid-state-lane (state el))]) (if (and l m (grid-range-contains? m (car l) (cdr l))) l (cons r c))))
       (define (side d at near far) (cond [(not m) at] [(> d 0) far] [(< d 0) near] [else at]))
       (define-values (to-r to-c)
         (step el (side dr (car lane) (and m (grid-range-top m)) (and m (grid-range-bottom m)))
               (side dc (cdr lane) (and m (grid-range-left m)) (and m (grid-range-right m)))
               dr dc edge? (if edge? (grid-view-text-at el r c) "")))
       (select! el (cell-selection to-r to-c))
       (when (merged el to-r to-c) (set-grid-state-lane! (state el) (cons to-r to-c)))])))
;; Where the other end of the selection moves from: away from the active cell, the edge of the range as it was grown; back
;; towards it, the near side of the merged cells that the end is in a line with, so that each key changes the range.
(define (extend-from el s dr dc)
  (match-define (grid-selection r c end-r end-c) s)
  (cond
    [(not (merges? el)) (values end-r end-c)]
    [else
     (match-define (grid-range top left bottom right) (selected-range el s))
     (define active (or (merged el r c) (grid-range r c r c)))
     (define (from d end near far first last in-line start stop)
       (cond [(> d 0) (if (>= end far) last (apply max end (map stop in-line)))]
             [(< d 0) (if (<= end near) first (apply min end (map start in-line)))]
             [else end]))
     (values (from dr end-r (grid-range-top active) (grid-range-bottom active) top bottom
                   (if (zero? dr) '() (merges-in el end-r left end-r right)) grid-range-top grid-range-bottom)
             (from dc end-c (grid-range-left active) (grid-range-right active) left right
                   (if (zero? dc) '() (merges-in el top end-c bottom end-c)) grid-range-left grid-range-right))]))

(define (go-to! el r c #:extend? [extend? #f])
  (define s (current el))
  (when s
    (define r* (clamp-r el r)) (define c* (clamp-c el c))
    (select! el (if extend?
                    (grid-selection (grid-selection-row s) (grid-selection-column s) r* c*)
                    (cell-selection r* c*)))))
(define (select-all! el)
  (select! el (grid-selection 0 0 (last-row el) (sub1 (ncols el))) #:scroll-to 'active)
  #t)

;; Whether column c is selected whole.
(define (whole-columns? el c)
  (define s (grid-view-selection el))
  (define range (and s (positive? (data-rows el)) (selected-range el s)))
  (and range (<= (grid-range-left range) c (grid-range-right range)) (= (grid-range-top range) 0) (= (grid-range-bottom range) (last-row el))))

;; Selects the cell or row a key names, as a click would, and brings it into view; #f when there is
;; none. A key is what the cell's or row's node has: '(cell r c) or '(row r).
(define (grid-view-select! el key)
  (match key
    [(list 'cell (? (below nrows el) r) (? (below ncols el) c)) (select! el (cell-selection r c)) #t]
    [(list 'row (? (below nrows el) r))
     #:when (positive? (ncols el))
     (select! el (grid-selection r 0 r (sub1 (ncols el))) #:scroll-to 'active) #t]
    [_ #f]))
(define ((below count el) v) (and (exact-nonnegative-integer? v) (< v (count el))))
