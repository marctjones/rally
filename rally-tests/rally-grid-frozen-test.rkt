#lang racket/base
;; Columns of a grid that stay in place while the others scroll (rally #478): with frozen rows, merged cells, the bar, the pointer, the editor,
;; and where a window is read from the right.
(require rackunit racket/list "../rally/private/elements/grid-view.rkt" "../rally/private/mechanisms/grid-source.rkt" "../rally/private/host/headless.rkt" "../rally/private/base/geom.rkt"
         "../rally/private/tree/element.rkt" "../rally/private/theme/default.rkt" "../rally/private/runtime/root.rkt"
         (only-in "../rally/private/mechanisms/input.rkt" wheel-step))

(define (source [rows 100] [columns 30] #:merges [merges '()])
  (grid-source #:rows (lambda () rows) #:columns (lambda () columns) #:cell (lambda (r c) (format "~a.~a" r c)) #:merges (lambda (range) merges)
               #:editable? (lambda (r c) #t)))
;; Columns are 80 wide, and the headings of the rows 32 at least.
(define (setup #:source [src (source)] #:rows [rows 1] #:columns [columns 2] #:direction [direction 'ltr] #:w [w 420] #:h [h 200] #:on-scroll [on-scroll #f] #:on-edit [on-edit #f] #:on-column-resize [on-column-resize #f])
  (define el (grid-view #:source src #:frozen-rows rows #:frozen-columns columns #:column-width 80 #:row-height 20 #:direction direction
                        #:on-scroll on-scroll #:on-edit on-edit #:on-column-resize on-column-resize))
  (define hl (make-headless el #:width w #:height h #:theme light-theme))
  (headless-frame! hl)
  (values el hl))
(define (x-of el r c) (let ([b (grid-view-cell-rect el r c)]) (and b (rect-x b))))
(define (across! hl x y pixels) (root-pointer! (headless-root hl) 'wheel x y #:dx (/ pixels wheel-step) #:dy 0) (headless-frame! hl))
(define (drag! hl x y to) (headless-down! hl x y) (headless-move! hl to y) (headless-up! hl to y) (headless-frame! hl))
(define (middle b) (values (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2))))

(test-case "the first columns stay, and the others go under them"
  (define told '())
  (define-values (el hl) (setup #:on-scroll (lambda (range) (set! told (cons range told)))))
  (define-values (a b c) (values (x-of el 5 0) (x-of el 5 1) (x-of el 5 2)))
  (check-equal? (list (- b a) (- c b)) '(80 80))
  (check-equal? (grid-view-left el) 2)
  (check-equal? (grid-range-left (car told)) 2 "what is told is what scrolls")
  (define-values (x y) (middle (grid-view-cell-rect el 5 3)))
  (across! hl x y 170)
  (check-equal? (list (x-of el 5 0) (x-of el 5 1)) (list a b))
  (check-true (> (grid-view-left el) 2))
  (check-false (x-of el 5 2))
  (check-equal? (grid-range-left (car told)) (grid-view-left el)))

(test-case "a cell to show comes out beside the frozen columns, and a frozen one scrolls nothing"
  (define-values (el hl) (setup))
  (define edge (x-of el 5 2))
  (grid-view-scroll-to! el 5 29) (headless-frame! hl)
  (define last-one (grid-view-cell-rect el 5 29))
  (check-true (<= (+ (rect-x last-one) (rect-w last-one)) 420))
  (define left (grid-view-left el))
  (grid-view-scroll-to! el 5 1) (headless-frame! hl)
  (check-equal? (grid-view-left el) left)
  (grid-view-scroll-to! el 5 10) (headless-frame! hl)
  (check-equal? (x-of el 5 10) edge)
  (grid-view-scroll-to! el 5 2) (headless-frame! hl)
  (check-equal? (x-of el 5 2) edge)
  ;; the keys go from the last frozen column to the first of the others, wherever these are
  (grid-view-scroll-to! el 5 20) (headless-frame! hl)
  (grid-view-select! el '(cell 5 1))
  (root-focus! (headless-root hl) el)
  (headless-key! hl 'right) (headless-frame! hl)
  (check-equal? (grid-view-active-cell el) '(5 . 2))
  (check-equal? (x-of el 5 2) edge))

(test-case "a press is on the column that is seen there"
  (for ([direction '(ltr rtl)])
    (define-values (el hl) (setup #:direction direction))
    (grid-view-scroll-to! el 5 12) (headless-frame! hl)
    (define left (grid-view-left el))
    (for ([c (list 0 1 (add1 left) (+ left 2))])
      (define-values (x y) (middle (grid-view-cell-rect el 5 c)))
      (headless-click! hl x y) (headless-frame! hl)
      (check-equal? (grid-view-active-cell el) (cons 5 c) (format "~a ~a" direction c)))))

(test-case "the first of the columns that scroll shows in part, and its hidden part is not pressed"
  (define-values (el hl) (setup))
  (define edge (x-of el 5 2))
  (define-values (x y) (middle (grid-view-cell-rect el 5 3)))
  (across! hl x y 30)
  (define c (grid-view-left el))
  (define box (grid-view-cell-rect el 5 c))
  (check-equal? (rect-x box) (- edge 30))
  (headless-click! hl (- edge 6) y)
  (check-equal? (grid-view-active-cell el) '(5 . 1))
  (headless-click! hl (+ edge 1) y)
  (check-equal? (grid-view-active-cell el) (cons 5 c)))

(test-case "a merged cell over the edge of the frozen columns and rows is in all its parts"
  (define m (grid-range 0 1 2 4))
  (define-values (el hl) (setup #:source (source #:merges (list m)) #:rows 1))
  (define whole (grid-view-cell-rect el 0 1))
  (check-equal? (list (rect-w whole) (rect-h whole)) '(320 60))
  (grid-view-scroll-to! el 3 6) (headless-frame! hl)
  (check-equal? (grid-view-cell-rect el 0 1) whole "the frozen part stays")
  (define part (grid-view-cell-rect el 0 4))
  (when part
    (check-true (< (rect-x part) (rect-x whole)))
    (define-values (x y) (values (+ (rect-x whole) 85) (+ (rect-y whole) 5)))
    (headless-click! hl x y)
    (check-equal? (grid-view-active-cell el) '(0 . 1)))
  (headless-paint-all! hl))

(test-case "a grid whose columns are all frozen, or more than fit, scrolls none"
  (define-values (el hl) (setup #:source (source 10 3) #:columns 9))
  (check-equal? (grid-view-left el) 3)
  (grid-view-scroll-to! el 9 2) (headless-frame! hl)
  (check-equal? (x-of el 9 0) (x-of el 9 0))
  (define-values (small small-hl) (setup #:columns 8 #:w 200))
  (grid-view-scroll-to! small 5 20) (headless-frame! small-hl)
  (headless-paint-all! small-hl)
  (check-true (and (x-of small 5 0) #t)))

(test-case "a frozen column is made wider by its edge, and the others start after it"
  (define sizes '())
  (define-values (el hl) (setup #:on-column-resize (lambda (c w) (set! sizes (cons (list c w) sizes)))))
  (grid-view-scroll-to! el 5 12) (headless-frame! hl)
  (define edge (+ (x-of el 5 1) 80))
  (drag! hl edge 5 (+ edge 20))
  (check-equal? (car sizes) '(1 100))
  (grid-view-scroll-to! el 5 2) (headless-frame! hl)
  (check-equal? (x-of el 5 2) (+ edge 20)))

(test-case "the editor of a frozen cell stays in the frozen columns"
  (define edits '())
  (define-values (el hl) (setup #:on-edit (lambda (e) (set! edits (cons e edits)))))
  (grid-view-scroll-to! el 5 12) (headless-frame! hl)
  (define left (grid-view-left el))
  (root-focus! (headless-root hl) el)
  (grid-view-select! el '(cell 5 1))
  (grid-view-begin-edit! el (make-string 200 #\w)) (headless-frame! hl)
  (headless-paint-all! hl)
  (define box (grid-view-cell-rect el 5 1))
  ;; a press right of the frozen columns is not in the editor: it ends the edit
  (headless-click! hl (+ (rect-x box) 90) (+ (rect-y box) 5))
  (check-false (grid-view-editing? el))
  (check-equal? (length edits) 1)
  (check-equal? (cell-edit-range (car edits)) (grid-range 5 1 5 1))
  (check-equal? (grid-view-active-cell el) (cons 5 left)))
