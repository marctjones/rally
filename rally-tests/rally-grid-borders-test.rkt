#lang racket/base
;; The borders of a grid's cells (rally #484): where the lines are, which of two shows, merged cells, and frozen rows and columns.
;; Current develop has no cell-border #:all and no 'double line; a line is solid, dashed or dotted, drawn on the cell's edge.
(require rackunit racket/list racket/match
         "../rally/private/base/geom.rkt" "../rally/private/runtime/display-list.rkt" "../rally/private/runtime/root.rkt" "../rally/private/drawing/color.rkt"
         "../rally/private/mechanisms/grid-source.rkt" "../rally/private/elements/grid-view.rkt" "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt")

(define red "#ff0000") (define blue "#0000ff")
(define (line color [width 1] [kind 'solid]) (cell-line #:width width #:color color #:kind kind))
(define (all line) (cell-border #:top line #:right line #:bottom line #:left line))
(define (grid borders #:merges [merges '()] #:frozen-rows [fr 0] #:frozen-columns [fc 0] #:headings? [headings? #t])
  (define el
    (grid-view #:source (grid-source #:rows (lambda () 40) #:columns (lambda () 20) #:cell (lambda (r c) "")
                                     #:cell-style (lambda (r c) (let ([b (hash-ref borders (cons r c) #f)]) (and b (cell-style #:border b))))
                                     #:merges (and (pair? merges) (lambda (range) merges)))
               #:column-width 70 #:row-height 20 #:frozen-rows fr #:frozen-columns fc #:headings? headings?))
  (define hl (make-headless el #:width 500 #:height 300 #:theme light-theme))
  (headless-frame! hl)
  (values el hl))
;; The boxes filled with a color, as (x y w h), each cut to its clip. Dashed and dotted lines are strokes.
(define (boxes el color)
  (define (same? paint) (and (or (string? paint) (rgba? paint)) (equal? (parse-color paint) (parse-color color))))
  (define all
    (let walk ([ops (element-display-list el)] [clip (rect 0 0 10000 10000)])
      (append* (for/list ([op (in-list ops)])
                 (match op
                   [(list 'clip x y w h inner) (walk inner (rect-intersect clip (rect x y w h)))]
                   [(list 'translate _ _ inner) (walk inner clip)]
                   [(list 'fill-rect (? same?) x y w h) (list (rect-intersect clip (rect x y w h)))]
                   [(list 'stroke-line (? same?) _ _ _ _ _) (list 'stroke)]
                   [_ '()])))))
  (filter (lambda (b) (or (symbol? b) (not (rect-empty? b)))) all))
(define (numbers b) (map inexact->exact (list (rect-x b) (rect-y b) (rect-w b) (rect-h b))))
(define (cell el r c) (numbers (grid-view-cell-rect el r c)))

(test-case "a border of one pixel is on each side of the cell"
  (define-values (el hl) (grid (hash '(2 . 2) (all (line red)))))
  (match-define (list x y w h) (cell el 2 2))
  (define bs (map numbers (boxes el red)))
  (check-equal? (length bs) 4)
  (check-not-false (findf (lambda (b) (and (= (caddr b) w) (= (cadddr b) 1) (= (cadr b) (- (+ y h) 1)))) bs) "bottom")
  (check-not-false (findf (lambda (b) (and (= (caddr b) 1) (= (cadddr b) h) (= (car b) (- (+ x w) 1)))) bs) "right"))

(test-case "one side alone, and a wider line is as wide as it says"
  (define-values (el hl) (grid (hash '(2 . 2) (cell-border #:bottom (line red 3)))))
  (match-define (list (list _ _ _ high)) (map numbers (boxes el red)))
  (check-equal? high 3))

(test-case "at the table's own edge the line is inside, with headings or not"
  (for ([headings? '(#t #f)])
    (define-values (el hl) (grid (hash '(0 . 0) (cell-border #:left (line red) #:top (line blue))) #:headings? headings?))
    (match-define (list x y w h) (cell el 0 0))
    (check-true (<= x (car (numbers (car (boxes el red)))) (+ x 1)))
    (check-true (<= y (cadr (numbers (car (boxes el blue)))) (+ y 1)))))

(test-case "of two lines at one edge the wider shows, then the left or upper cell's"
  (define (winner left right)
    (define-values (el hl) (grid (hash '(2 . 2) (cell-border #:right (left red)) '(2 . 3) (cell-border #:left (right blue)))))
    (define down
      (let-values ([(el2 hl2) (grid (hash '(2 . 2) (cell-border #:bottom (left red)) '(3 . 2) (cell-border #:top (right blue))))])
        (list (pair? (boxes el2 red)) (pair? (boxes el2 blue)))))
    (define across (list (pair? (boxes el red)) (pair? (boxes el blue))))
    (check-equal? across down)
    (match across ['(#t #f) 'first] ['(#f #t) 'second] [other other]))
  (define ((of width) color) (line color width))
  (check-equal? (winner (of 1) (of 2)) 'second)
  (check-equal? (winner (of 2) (of 1)) 'first)
  (check-equal? (winner (of 1) (of 1)) 'first))

(test-case "a merged cell has the border of its first cell, round all of it"
  (define-values (el hl) (grid (hash '(1 . 1) (all (line red)) '(2 . 2) (all (line blue))) #:merges (list (grid-range 1 1 2 2))))
  (match-define (list x y w h) (cell el 1 1))
  (check-equal? (boxes el blue) '() "not that of a covered one")
  (define bs (map numbers (boxes el red)))
  (check-true (pair? bs))
  (check-true (<= (apply min (map car bs)) x))
  (check-true (>= (apply max (map (lambda (b) (+ (car b) (caddr b))) bs)) (+ x w -1)))
  (check-true (>= (apply max (map (lambda (b) (+ (cadr b) (cadddr b))) bs)) (+ y h -1))))

(test-case "a line under a frozen row stays while the rest scrolls, and one of a cell that scrolled away goes"
  (define-values (el hl) (grid (hash '(0 . 1) (cell-border #:bottom (line red)) '(1 . 0) (cell-border #:right (line blue 2)) '(1 . 1) (cell-border #:top (line blue 2)))
                               #:frozen-rows 1 #:frozen-columns 1))
  (check-equal? (length (boxes el red)) 0 "the wider line of the cell under it shows")
  (check-equal? (length (boxes el blue)) 2)
  (grid-view-scroll-to! el 39 1) (headless-frame! hl)
  (check-equal? (length (boxes el red)) 1)
  (check-equal? (boxes el blue) '()))

(test-case "dashes and dots are drawn as strokes for an edge"
  (for ([kind '(dashed dotted)])
    (define-values (el hl) (grid (hash '(2 . 2) (cell-border #:bottom (line red 1 kind)))))
    (check-not-false (member 'stroke (boxes el red)))))

(test-case "a border says what it is made of, and refuses what is none"
  (define b (cell-border #:top (cell-line) #:right (cell-line) #:bottom (cell-line) #:left #f))
  (check-equal? (list (cell-border-top b) (cell-border-left b)) (list (cell-line #:width #f #:color #f #:kind 'solid) #f))
  (check-equal? (cell-style-border (cell-style #:border b)) b)
  (check-false (cell-style-border (cell-style)))
  (for ([bad (list (lambda () (cell-line #:width 0)) (lambda () (cell-line #:kind 'wavy)) (lambda () (cell-border #:top 1)))])
    (check-exn exn:fail:contract? bad)))
