#lang racket/base
;; How high rows are (rally #105).
;; #:row-height is a number, 'content (as high as what is in the row's cells, at least a usual row), or a procedure from a
;; row to either, or #f for a usual one. Nothing adds up the heights of all the rows: the view is kept as a row and how much of
;; it is scrolled out, and found from there (base/row-scroll.rkt), so only rows in view or passed on the way are asked.
(require racket/math "../../tree/element.rkt" "../../mechanisms/grid-source.rkt" "../../paint-kit/base.rkt" "state.rkt" "table.rkt" "merges.rkt"
         "styled.rkt")
(provide body-top height-of heights content-height)

(define (body-top el) (+ (heading-h el) (heights el 0 (frozen el))))

;; -> a procedure from a row of the grid to its height
(define (height-of el)
  (define asked (property el 'row-height))
  (define usual (row-h el))
  (cond
    [(or (not asked) (real? asked)) (lambda (r) usual)]
    [else
     (define n (data-rows el))
     (define measured (measures el))
     (lambda (r)
       (define h (cond [(>= r n) #f] [(procedure? asked) (asked r)] [else asked]))
       (cond [(not h) usual]
             [(eq? h 'content) (hash-ref! measured r (lambda () (content-height el r)))]
             [(and (rational? h) (positive? h)) h]
             [else (element-error el (raise-arguments-error 'grid-view "#:row-height did not give a height, a number more than 0, 'content or #f" "row" r "it gave" h))]))]))
;; How high rows from up to to are together.
(define (heights el from to)
  (define asked (property el 'row-height))
  (if (or (not asked) (real? asked))
      (* (max 0 (- to from)) (row-h el))
      (let ([height (height-of el)]) (for/sum ([r (in-range from to)]) (height r)))))
(define (measures el)
  (define key (list (data-now el) (ncols el) (property el 'column-width) (property el 'column-widths) (look-ref (element-look el) 'font) (row-h el)))
  (define kept (grid-state-measures (state el)))
  (cond [(and kept (equal? (car kept) key)) (cdr kept)]
        [else (define rows (make-hasheqv)) (set-grid-state-measures! (state el) (cons key rows)) rows]))
;; Only a cell with a style can ask for more than a usual row. One merged over several rows asks for nothing.
(define (content-height el r)
  (define s (src el))
  (define n (ncols el))
  (define merges (row-merges el r))
  (for/fold ([h (row-h el)]) ([c (in-range n)])
    (define st (grid-source-cell-style s r c))
    (define m (and st (merge-of merges r c)))
    (cond
      [(or (not st) (and m (not (and (= (grid-range-top m) (grid-range-bottom m)) (= c (grid-range-left m)))))) h]
      [else
       (define w (if m (- (columns-before el (add1 (grid-range-right m))) (columns-before el c)) (col-w el c)))
       (max h (+ (* 2 pad-y) (exact-ceiling (styled-height el (shown-text-at el r c) (cell-font el r c st) (- w (* 2 pad) (indent-of st (align-at el r c))) st))))])))
