#lang racket/base
;; A grid paints the rows that changed, and draws the others from what it kept (rally #644). What shows is always what a grid made
;; now would show.
(require rackunit racket/list "../rally/main.rkt" "../rally/grid.rkt" (only-in "../rally/draw.rkt" fill-rect!) (only-in "../rally/editor.rkt" text-style)
         "../rally/private/host/headless.rkt" "../rally/private/base/geom.rkt")

(define cells (make-hash)) (define styles (make-hash))
(define revision (signal 0))
(define merged '())
(define drawing? #f)
(define asked 0)
(define (source revision)
  (grid-source #:rows (lambda () 200) #:columns (lambda () 30)
               #:cell (lambda (r c) (set! asked (add1 asked)) (hash-ref cells (cons r c) (lambda () (format "~a.~a" r c))))
               #:cell-kind (lambda (r c) (if (= r 7) 'section 'plain))
               #:cell-style (lambda (r c) (hash-ref styles (cons r c) #f))
               #:cell-drawing (lambda (r c) (and drawing? (= r 6) (= c 1) (let ([v (signal-peek revision)]) (cell-drawing (lambda (g w h look) (fill-rect! g "red" 0 0 (modulo v 40) h))))))
               #:merges (lambda (range) merged)
               #:revision revision))
(define (grid #:selection [selection #f] revision)
  (grid-view #:source (source revision) #:column-width 60 #:row-height 20 #:frozen-columns 1 #:frozen-rows 1 #:selection selection))
(define selection (signal #f))
(define g (grid revision #:selection selection))
(define h (make-headless g #:width 500 #:height 300 #:theme light-theme))
(define (changed!) (signal-update! revision add1) (headless-frame! h))
(define (as-new? what [row 0])
  (headless-frame! h)
  (define other (grid (signal (signal-peek revision)) #:selection (signal-peek selection)))
  (define h2 (make-headless other #:width 500 #:height 300 #:theme light-theme))
  (headless-frame! h2)
  (grid-view-scroll-to! other row 0) (headless-frame! h2)
  (check-equal? (headless-picture h) (headless-picture h2) what))
(headless-frame! h)
(for ([_ 2]) (changed!))                       ; from the second painting on, rows are kept

(test-case "one changed value damages its row, and no more than its neighbours' edges"
  (hash-set! cells '(4 . 2) "changed")
  (define damage (changed!))
  (check-true (pair? damage))
  (check-true (<= (apply + (map rect-h damage)) 40) (format "~s" damage))
  (as-new? "a changed value")
  (check-equal? (changed!) '() "and nothing changed is nothing painted"))

(test-case "what shows is what a new grid shows, whatever changed"
  (random-seed 644)
  (define (at) (cons (random 14) (random 8)))
  (for ([i 60])
    (case (random 8)
      [(0 1 2) (hash-set! cells (at) (list-ref '("" "x" "a longer text than the cell has room for" "7") (random 4)))]
      [(3) (hash-set! styles (at) (cell-style #:fill (list-ref '("yellow" "#c0e0ff") (random 2)) #:text (text-style #:underline 'line)))]
      [(4) (hash-set! styles (at) (cell-style #:overflow? #t))]
      [(5) (hash-set! styles (at) (cell-style #:border (cell-border #:bottom (cell-line #:width 2)) #:mark (cell-mark "Note")))]
      [(6) (hash-remove! styles (at))]
      [(7) (signal-set! selection (let ([a (at)] [b (at)]) (grid-selection (car a) (cdr a) (car b) (cdr b))))])
    (changed!)
    (as-new? (format "after change ~a" i))))

(test-case "merged cells, and a program's drawing, which may go by anything"
  (set! merged (list (grid-range 3 2 5 3)))
  (changed!) (as-new? "merged")
  (set! merged '())
  (changed!) (as-new? "and apart again")
  (set! drawing? #t)
  (for ([_ 3]) (changed!) (as-new? "drawn")))

(test-case "a grid that is scrolled draws the rows that stay from what it kept"
  (for ([_ 2]) (changed!))
  (grid-view-scroll-to! g 40 0) (as-new? "scrolled" 40)
  (grid-view-scroll-to! g 1 0) (as-new? "and back"))
