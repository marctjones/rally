#lang racket/base
;; Rows of a text at places on a surface (placed-text.rkt, rally #468): the scroll's placement, and those that the text view makes none
;; of yet: rows far apart, a table's row cut in two, and a row that stands in two places.
(require rackunit racket/list racket/string "pixels.rkt" "../rally/private/base/geom.rkt" "../rally/private/base/text-lib.rkt" "../rally/private/base/rich-text.rkt"
         "../rally/private/drawing/font.rkt" "../rally/private/drawing/gfx.rkt" "../rally/private/elements/text-view.rkt" (only-in "../rally/private/elements/text/geometry.rkt" placed text-column)
         "../rally/private/elements/text/paint.rkt" "../rally/private/host/headless.rkt" "../rally/private/mechanisms/placed-text.rkt"
         "../rally/private/mechanisms/text-flow.rkt" "../rally/private/runtime/root.rkt" "../rally/private/theme/default.rkt" "../rally/private/tree/text-decoration.rkt")

(define (flow s #:width [w 200] . ds)
  (make-text-flow (string->rope s) #:theme light-theme #:font (font #:size 14 #:family 'sans-serif) #:ink "black" #:width w #:sources (list (decoration-set ds))))
(define (all-rows f) (let loop ([r (flow-top-row f 0)]) (if r (cons r (loop (flow-row-after f r))) '())))
(define (starts p) (for/list ([r (placement-rows p)]) (flow-row-start (placed-row-row r))))
(define-check (check-around? r x y) (unless (and (<= (rect-x r) x (rect-right r)) (<= (rect-y r) y (rect-bottom r))) (fail-check (format "~a, ~a is not in ~a" x y r))))
(define numbered (string-join (for/list ([i 40]) (format "line ~a" i)) "\n"))

(test-case "the scroll's rows follow one another, from the one at the top to the surface's end"
  (define f (flow numbered))
  (define h (flow-row-height (car (all-rows f))))
  (define p (scroll-placement f (flow-row-start (list-ref (all-rows f) 5)) 3 10 4 0 100))
  (check-equal? (car (starts p)) (flow-row-start (list-ref (all-rows f) 5)))
  (check-equal? (placed-row-y (car (placement-rows p))) 1)
  (for ([a (placement-rows p)] [b (cdr (placement-rows p))]) (check-= (placed-row-y b) (+ (placed-row-y a) h) 1e-6))
  (check-true (<= 100 (+ (placed-row-y (last (placement-rows p))) h)))
  ;; what is asked of a place outside goes on to there
  (define up (scroll-placement f (flow-row-start (list-ref (all-rows f) 5)) 0 10 4 (* -2 h) 100))
  (check-equal? (car (starts up)) (flow-row-start (list-ref (all-rows f) 2)))
  (check-equal? (length (starts (scroll-placement f 0 0 0 0 -500 100))) (length (starts (scroll-placement f 0 0 0 0 0 100))) "no row is above the first"))

(test-case "a position and the point where it is drawn find each other, in a scrolled view and in rows that are apart"
  (define f (flow (string-append numbered "\nשלום עולם and more words that wrap in a line of this width") (virtual-text 8 "hint") (hide-range 20 24)))
  (define rows (all-rows f))
  (define h (flow-row-height (car rows)))
  (define scrolled (scroll-placement f 0 0 12 0 0 5000))
  (define apart (placement f (for/list ([r rows] [i (in-naturals)]) (placed-row r 30 (* i 2 h) 0 5000))))
  (for* ([p (list scrolled apart)] [pos (in-range (rope-length (text-flow-text f)))] #:unless (< 20 pos 24))
    (define c (placement-caret p pos 'after))
    (define-values (q side) (placement-position-at p (rect-x c) (+ (rect-y c) 2)))
    (define back (placement-caret p q side))
    (check-= (rect-x back) (rect-x c) 1.01 (format "~a and ~a" pos q))
    (check-equal? (rect-y back) (rect-y c)))
  (check-around? (placement-caret apart (flow-row-start (list-ref rows 25)) 'after) 30 (+ (* 25 2 h) 5))
  (check-equal? (length (placement-range-rects apart 0 (flow-row-end (list-ref rows 21)))) (length (placement-range-rects scrolled 0 (flow-row-end (list-ref rows 21))))))

;; "above", a table whose cells have several lines, and "below", in a view
(define (table-view)
  (define d (text-document "above\nbelow" #:extensions (list (rich-text-extension))))
  (define long (string-join (for/list ([i 12]) (format "words ~a" i)) " "))
  (define-values (change _sel) (insert-table (state-rich-text d) 6 (table-text (list (list "one" "two") (list long "four")))))
  (define-values (new _tr) (state-dispatch/filtered d (rich-text-transaction d change)))
  (define el (text-view new))
  (define hl (make-headless el #:width 220 #:height 300 #:theme light-theme))
  (headless-frame! hl)
  el)
(define (row-of p i) (list-ref (placement-rows p) i))

(test-case "a table's row cut between two of its lines: each half has its own lines, and all of them are found"
  (define el (table-view))
  (define p (placed el))
  (define f (placement-flow p))
  (define r (row-of p 2))
  (define row (placed-row-row r))
  (check-true (and (flow-row-table row) #t))
  (define tops (remove-duplicates (for/list ([place (flow-row-places f row)]) (flow-place-y place))))
  (check-true (> (length tops) 3) "it has several lines")
  (define cut (list-ref (sort tops <) 2))
  ;; the first half ends at 100, the second one starts at 500, on what would be another page
  (define halves (placement f (list (placed-row row 0 (- 100 cut) 0 100) (placed-row row 0 (- 500 cut) 500 900))))
  (define in-sight (filter placed-line-in-sight? (placement-lines halves)))
  (check-equal? (sort (map (lambda (l) (flow-row-start (placed-line-line l))) in-sight) <)
                (sort (map (lambda (place) (flow-row-start (flow-place-line place))) (flow-row-places f row)) <) "each line shows once")
  (for ([l in-sight]) (check-true (or (<= (+ (placed-line-top l) (placed-line-height l)) 101) (>= (placed-line-top l) 499))))
  (check-equal? (map placed-line-line (placement-text-lines halves)) (map placed-line-line (sort in-sight < #:key (lambda (l) (flow-row-start (placed-line-line l))))))
  (check-true (andmap placed-line-in-sight? (placement-text-lines halves)))
  ;; carets and points
  (for ([l in-sight])
    (define pos (flow-row-start (placed-line-line l)))
    (define c (placement-caret halves pos 'after))
    (check-equal? (rect-y c) (placed-line-top l))
    (define-values (q _side) (placement-position-at halves (rect-x c) (+ (rect-y c) 2)))
    (check-equal? q pos))
  (check-equal? (length (placement-range-rects halves (flow-row-start row) (rope-length (text-flow-text f)))) (length (placement-range-rects (placement f (list (placed-row row 0 0 0 900))) (flow-row-start row) (rope-length (text-flow-text f)))) "a selection has every line once"))

(test-case "a row that stands in two places is told of once, and both take a point"
  (define f (flow numbered))
  (define r (car (all-rows f)))
  (define p (placement f (list (placed-row r 0 0 0 50) (placed-row r 0 500 500 550))))
  (check-equal? (length (placement-lines p)) 2)
  (check-equal? (length (placement-text-lines p)) 1)
  (for ([y '(5 505)]) (define-values (pos _side) (placement-position-at p 0 y)) (check-equal? pos 0))
  (check-equal? (length (placement-range-rects p 0 3)) 2)
  (check-around? (placement-caret p 0 'after) 0 5)
  ;; when the first is out of sight, the other one is where the caret shows
  (check-around? (placement-caret (placement f (list (placed-row r 0 0 40 50) (placed-row r 0 500 500 550))) 0 'after) 0 505)
  (check-false (placement-caret (placement f (list (placed-row r 0 0 40 50))) 0 'after))
  (define-values (pos side) (placement-position-at (placement f '()) 5 5))
  (check-false pos) (check-false side))

(define (pixels i) (define w (image-width i)) (define h (image-height i)) (define bs (make-bytes (* 4 w h))) (get-argb-pixels i 0 0 w h bs) bs)
(define (rows-of-pixels bs w from to) (subbytes bs (* 4 w from) (* 4 w to)))

(test-case "painting draws the rows where they are placed, whoever placed them"
  (define el (table-view))
  (text-view-select! el 2 9)
  (define p (placed el))
  (define-values (tx tw) (text-column el))
  (define (drawn . rows)
    (define i (make-image 220 700 #:opaque? #t))
    (paint-placement! el (image-gfx i) (placement (placement-flow p) rows) (text-view-state-of el) tx tw 0 220)
    (pixels i))
  (define r (row-of p 2))
  (define row (placed-row-row r))
  (define (at y top bottom) (placed-row row (placed-row-x r) y top bottom))
  (define h (inexact->exact (ceiling (flow-row-height row))))
  (define whole (drawn (at 0 0 700)))
  (check-false (equal? (rows-of-pixels whole 220 0 h) (rows-of-pixels whole 220 h (* 2 h))) "there is something to see")
  (check-equal? (rows-of-pixels (drawn (at 300 0 700)) 220 300 (+ 300 h)) (rows-of-pixels whole 220 0 h) "lower down it is the same")
  ;; cut in two, with room between: together they are the whole
  (define halves (drawn (at 0 0 40) (at 200 240 700)))
  (check-equal? (rows-of-pixels halves 220 0 40) (rows-of-pixels whole 220 0 40))
  (check-equal? (rows-of-pixels halves 220 240 (+ 200 h)) (rows-of-pixels whole 220 40 h))
  (check-equal? (rows-of-pixels halves 220 40 240) (rows-of-pixels (drawn) 220 40 240) "nothing between them"))
