#lang racket/base
;; The table as the grid shows it: what the source says, the line for a new row after its last one, the headings, and how wide columns are.
(require racket/math (only-in "../../tree/action.rkt" perform) "../../tree/element.rkt" "../../mechanisms/grid-source.rkt" (only-in "../../tree/signal.rkt" signal-observe! signal-peek)
         (only-in "../../base/words.rkt" word) (only-in "../../drawing/look.rkt" text-size) "../../paint-kit/base.rkt" "state.rkt")
(provide choices-at index/c pad pad-y src follow! data-rows nrows adds-rows? new-row? grid-view-text-at shown-text-at drawing-at grid-view-edit-text-at kind-at align-at
  grid-view-row-label row-name grid-view-takes-text? ncols row-h headings? heading-h frozen frozen-columns data-now columns-before gutter-w grid-view-column-width
  col-w clamp-r clamp-c last-row)

(define index/c exact-nonnegative-integer?)

(define pad 6)          ; a cell's text inset
(define pad-y 3)        ; and above and below it, where it has a style

(define (src el) (property el 'source))
;; While the grid is in a window, a change of its source's data (the source's revision, grid-source.rkt) asks for
;; a frame, which reads the cells in view again. Called where the source is read for a frame, so a new source
;; is followed in place of the old.
(define (follow! el)
  (define source (src el))
  (unless (eq? source (grid-state-followed (state el)))
    (set-grid-state-followed! (state el) source)
    (define revision (grid-source-revision source))
    (define (seen!) (set-grid-state-seen-revision! (state el) (and revision (signal-peek revision))))
    (define (heard _)
      (seen!)
      (invalidate! el '(measure paint accessibility)))
    (seen!)
    (link! el 'source
           (lambda ()
             ;; a grid that comes back into a window catches up with what changed while it was out
             (when (and revision (not (equal? (signal-peek revision) (grid-state-seen-revision (state el)))))
               (heard #f))
             (define stop (and revision (signal-observe! revision heard)))
             (lambda () (when stop (stop)))))))
;; The source's rows, and the grid's: one more where a new row is typed.
(define (data-rows el) (grid-source-rows (src el)))
(define (nrows el) (+ (data-rows el) (if (adds-rows? el) 1 0)))
(define (adds-rows? el) (and (property el 'on-row-add) (positive? (ncols el))))
;; The texts that the cell r c may be, when it is edited by choosing one; or #f
(define (choices-at el r c)
  (define f (property el 'choices))
  (and f (perform #:default #f #:element el #:name 'choices f r c)))
(define (new-row? el r) (and (adds-rows? el) (= r (data-rows el))))
;; What the source says of a row, and what is so of the line for a new one. new?: whether r is that, for who asks several of these of each cell.
(define (grid-view-text-at el r c [new? (new-row? el r)]) (if new? "" (grid-source-cell (src el) r c)))
;; What the program draws in the cell, and the text that is drawn there: none where its drawing stands for it (rally #639).
(define (drawing-at el r c [new? (new-row? el r)]) (and (not new?) (grid-source-cell-drawing (src el) r c)))
(define (shown-text-at el r c)
  (define d (drawing-at el r c))
  (if (and d (not (cell-drawing-text? d))) "" (grid-view-text-at el r c)))
;; What an edit of the cell begins with.
(define (grid-view-edit-text-at el r c) (if (new-row? el r) "" (grid-source-cell-edit-text (src el) r c)))
(define (kind-at el r c [new? (new-row? el r)]) (if new? 'plain (grid-source-cell-kind (src el) r c)))
(define (align-at el r c [new? (new-row? el r)]) (if new? 'start (grid-source-align (src el) r c)))
(define (grid-view-row-label el r) (if (new-row? el r) "+" (grid-source-row-label (src el) r)))
(define (row-name el r) (if (new-row? el r) (word 'new-row) (grid-source-row-label (src el) r)))
(define (grid-view-takes-text? el r c)
  (or (new-row? el r) (and (property el 'on-edit) (grid-source-editable? (src el) r c))))
(define (ncols el) (grid-source-columns (src el)))
(define (row-h el) (let ([h (property el 'row-height)]) (if (real? h) h (look-ref (element-look el) 'control-height))))   ; a row's, where nothing says another
(define (headings? el) (property el 'headings?))
(define (heading-h el) (if (headings? el) (row-h el) 0))
(define (frozen el) (min (property el 'frozen-rows) (data-rows el)))
(define (frozen-columns el) (min (property el 'frozen-columns) (ncols el)))
;; The heights that were measured, by row: kept until the data, a column's width or the font is another.
(define (data-now el) (let ([revision (grid-source-revision (src el))]) (cons (src el) (and revision (signal-peek revision)))))
;; How wide the first n columns are.
(define (columns-before el n)
  (define w (property el 'column-width))
  (+ (* w n) (for/sum ([(c cw) (in-hash (property el 'column-widths))] #:when (< c n)) (- cw w))))

;; The gutter fits the longest row number.
(define (gutter-w el)
  (cond
    [(not (headings? el)) 0]
    [else
     (define n (data-rows el))
     (define label (if (zero? n) "0" (grid-source-row-label (src el) (sub1 n))))
     (define-values (tw th) (text-size label (look-ref (element-look el) 'font)))
     (max 32 (+ (exact-ceiling tw) (* 2 pad)))]))

(define (grid-view-column-width el c)
  (hash-ref (property el 'column-widths) c (lambda () (property el 'column-width))))
(define col-w grid-view-column-width)

(define (clamp-r el r) (max 0 (min r (sub1 (nrows el)))))
(define (clamp-c el c) (max 0 (min c (sub1 (ncols el)))))
;; The last row of the source's, or the line for a new one where there is none.
(define (last-row el) (max 0 (sub1 (data-rows el))))
