#lang racket/base
;; Making columns and rows another size.
(require racket/math "../../tree/element.rkt" "../../tree/action.rkt" "../../mechanisms/grid-source.rkt" (only-in "../../drawing/look.rkt" text-size)
         "../../paint-kit/base.rkt" "state.rkt" "table.rkt" "styled.rkt" "heights.rkt" "geometry.rkt")
(provide set-column-width! set-row-height! fit-width)

(define min-column 16)
(define min-row 10)

(define (set-column-width! el c w)
  (define w* (max min-column (exact-round w)))
  (unless (= w* (col-w el c))
    (set-uncontrolled! el 'column-widths (hash-set (property el 'column-widths) c w*))
    (invalidate! el '(paint accessibility))
    (define f (property el 'on-column-resize))
    (when f (perform #:element el f c w*))))

;; What the program makes of it, its #:row-height gives: the grid keeps no height of a row.
(define (set-row-height! el r h)
  (define h* (max min-row (exact-round h)))
  (unless (or (new-row? el r) (>= r (data-rows el)) (= h* ((height-of el) r)))
    (run-callback! el 'on-row-resize r h*)
    ;; the same procedure may give another height now
    (set-grid-state-bars! (state el) #f)
    (invalidate! el '(measure paint accessibility))))

;; The width that shows the widest text of column c among the rows in view and its heading.
(define (fit-width el c)
  (define font (look-ref (element-look el) 'font))
  (define bold (look-ref (element-look el 'header) 'font font))
  (define (w-of s f) (let-values ([(w h) (text-size (display-text s) f)]) w))
  (define (cell-w r)
    (define st (style-at el r c))
    (define m (merge-shown-at el r c))
    (define t (grid-view-text-at el r c))
    (cond [(and m (< (grid-range-left m) (grid-range-right m))) 0]           ; over several columns: no one of them is for it
          [(not st) (w-of t (if (eq? (kind-at el r c) 'header) bold font))]
          [(wraps? st) (min (+ (indent-of st (align-at el r c)) (w-of t (cell-font el r c st))) (- (col-w el c) (* 2 pad) 2))]
          [else (+ (indent-of st (align-at el r c)) (w-of t (cell-font el r c st)))]))
  (exact-ceiling
   (+ (* 2 pad) 2
      (for/fold ([m (w-of (grid-source-column-label (src el) c) font)]) ([r (in-list (shown-rows el))])
        (max m (cell-w r))))))
