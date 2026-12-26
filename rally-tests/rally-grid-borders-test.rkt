#lang racket/base
;; The borders of a grid's cells (rally #484): where the lines are, which of two shows, merged cells, and frozen rows and columns.
(require rackunit racket/list racket/match
         "../rally/private/base/geom.rkt" "../rally/private/runtime/display-list.rkt" "../rally/private/runtime/root.rkt" "../rally/private/drawing/color.rkt" "../rally/private/drawing/theme.rkt"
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
;; The boxes filled with a color, as (x y w h), each cut to its clip.
(define (boxes el color)
  (define (same? paint) (and (or (string? paint) (rgba? paint)) (equal? (parse-color paint) (parse-color color))))
  (define all
    (let walk ([ops (element-display-list el)] [clip (rect 0 0 10000 10000)])
      (append* (for/list ([op (in-list ops)])
                 (match op
                   [(list 'clip x y w h inner) (walk inner (rect-intersect clip (rect x y w h)))]
                   [(list 'translate _ _ inner) (walk inner clip)]
                   [(list 'fill-rect (? same?) x y w h) (list (rect-intersect clip (rect x y w h)))]
                   [(list 'fill-path (? same?) _ _ _) (list 'path)]
                   [_ '()])))))
  (filter (lambda (b) (or (symbol? b) (not (rect-empty? b)))) all))
(define (numbers b) (map inexact->exact (list (rect-x b) (rect-y b) (rect-w b) (rect-h b))))
(define (cell el r c) (numbers (grid-view-cell-rect el r c)))

(test-case "a border of one pixel is where the grid's line is, on each side, and its corners are closed"
  (define-values (el hl) (grid (hash '(2 . 2) (all (line red)))))
  (match-define (list x y w h) (cell el 2 2))
  (check-equal? (sort (map numbers (boxes el red)) < #:key (lambda (b) (+ (car b) (* 1000 (cadr b)) (* 1/10 (caddr b)))))
                (sort (list (list (- x 1) (- y 1) (+ w 1) 1) (list (- x 1) (+ y h -1) (+ w 1) 1) (list (- x 1) (- y 1) 1 (+ h 1)) (list (+ x w -1) (- y 1) 1 (+ h 1)))
                      < #:key (lambda (b) (+ (car b) (* 1000 (cadr b)) (* 1/10 (caddr b)))))))

(test-case "one side alone, and a wider line goes over the edge to both sides"
  (define-values (el hl) (grid (hash '(2 . 2) (cell-border #:bottom (line red 3)))))
  (match-define (list x y w h) (cell el 2 2))
  (match-define (list (list _ top _ high)) (map numbers (boxes el red)))
  (check-equal? (list top high) (list (+ y h -2) 3)))

(test-case "at the table's own edge the line is inside, with headings or not"
  (for ([headings? '(#t #f)])
    (define-values (el hl) (grid (hash '(0 . 0) (cell-border #:left (line red) #:top (line blue))) #:headings? headings?))
    (match-define (list x y w h) (cell el 0 0))
    (check-equal? (car (numbers (car (boxes el red)))) x)
    (check-equal? (cadr (numbers (car (boxes el blue)))) y)))

(test-case "of two lines at one edge the wider shows, then the left or upper cell's"
  (define (winner left right)
    (define-values (el hl) (grid (hash '(2 . 2) (cell-border #:right (left red)) '(2 . 3) (cell-border #:left (right blue)))))
    (define down
      (let-values ([(el2 hl2) (grid (hash '(2 . 2) (cell-border #:bottom (left red)) '(3 . 2) (cell-border #:top (right blue))))])
        (list (pair? (boxes el2 red)) (pair? (boxes el2 blue)))))
    (define across (list (pair? (boxes el red)) (pair? (boxes el blue))))
    (check-equal? across down)
    (match across ['(#t #f) 'first] ['(#f #t) 'second] [other other]))
  (define ((of width [kind 'solid]) color) (line color width kind))
  (check-equal? (winner (of 1 'solid) (of 2 'dotted)) 'second)
  (check-equal? (winner (of 2 'dotted) (of 1 'solid)) 'first)
  (check-equal? (winner (of 1 'dotted) (of 1 'solid)) 'first)
  (check-equal? (winner (of 1) (of 1)) 'first))

(test-case "a merged cell has the border of its first cell, round all of it"
  (define-values (el hl) (grid (hash '(1 . 1) (all (line red)) '(2 . 2) (all (line blue))) #:merges (list (grid-range 1 1 2 2))))
  (match-define (list x y w h) (cell el 1 1))
  (check-equal? (boxes el blue) '() "not that of a covered one")
  (define bs (map numbers (boxes el red)))
  (check-equal? (apply min (map car bs)) (- x 1))
  (check-equal? (apply max (map (lambda (b) (+ (car b) (caddr b))) bs)) (+ x w))
  (check-equal? (apply max (map (lambda (b) (+ (cadr b) (cadddr b))) bs)) (+ y h))
  ;; nothing inside it
  (check-false (for/or ([b (in-list bs)]) (and (< (+ x 2) (car b) (+ x w -2)) (< (caddr b) 5)))))

(test-case "a line under a frozen row stays while the rest scrolls, and one of a cell that scrolled away goes"
  (define-values (el hl) (grid (hash '(0 . 1) (cell-border #:bottom (line red)) '(1 . 0) (cell-border #:right (line blue 2)) '(1 . 1) (cell-border #:top (line blue 2)))
                               #:frozen-rows 1 #:frozen-columns 1))
  (check-equal? (length (boxes el red)) 0 "the wider line of the cell under it shows")
  (check-equal? (length (boxes el blue)) 2)
  (grid-view-scroll-to! el 39 1) (headless-frame! hl)
  (check-equal? (length (boxes el red)) 1)
  (check-equal? (boxes el blue) '())
  (match-define (list x y w h) (cell el 0 1))
  (check-equal? (cadr (numbers (car (boxes el red)))) (+ y h -1)))

(test-case "dashes and dots are drawn as one shape for an edge"
  (for ([kind '(dashed dotted)])
    (define-values (el hl) (grid (hash '(2 . 2) (cell-border #:bottom (line red 1 kind)))))
    (check-equal? (boxes el red) '(path))))

(test-case "a line that names no width and no color has the theme's"
  (define-values (el hl) (grid (hash '(2 . 2) (cell-border #:bottom (cell-line)))))
  (match-define (list x y w h) (cell el 2 2))
  (define found (filter (lambda (b) (equal? (cadr b) (+ y h -1))) (map numbers (boxes el (theme-color light-theme 'text)))))
  (check-equal? found (list (list (- x 1) (+ y h -1) (+ w 1) 1)))
  (for ([theme (list light-theme dark-theme)])
    (check-not-equal? (theme-color theme 'text) (theme-color theme 'stroke) "told from the grid's own lines")))

(test-case "a merged cell's border and that of each cell beside it meet along the whole side"
  (define-values (el hl) (grid (hash '(1 . 1) (all (line red)) '(2 . 3) (cell-border #:left (line blue 3))) #:merges (list (grid-range 1 1 2 2))))
  (match-define (list x y w h) (cell el 2 3))
  (check-equal? (map numbers (boxes el blue)) (list (list (- x 2) (- y 2) 3 (+ h 3))) "beside its second row"))

(test-case "a border says what it is made of, and refuses what is none"
  (define b (cell-border #:top (cell-line) #:right (cell-line) #:bottom (cell-line)))
  (check-equal? (list (cell-border-top b) (cell-border-left b)) (list (cell-line #:width #f #:color #f #:kind 'solid) #f))
  (check-equal? (cell-style-border (cell-style #:border b)) b)
  (check-false (cell-style-border (cell-style)))
  (for ([bad (list (lambda () (cell-line #:width 0)) (lambda () (cell-line #:kind 'wavy)) (lambda () (cell-border #:top 1)))])
    (check-exn exn:fail:contract? bad)))
