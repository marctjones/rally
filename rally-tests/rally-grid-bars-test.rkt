#lang racket/base
;; The data grid's scroll bars (rally #106): a strip down the right when the rows do not fit and one along
;; the bottom when the columns do not, each with a thumb that drags and a track that pages, on the scroll
;; bar the scroll area and the text view use (paint-kit/scroll-bar.rkt). Headless.
(require rackunit racket/list
         "../rally/private/base/geom.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/input.rkt" "../rally/private/mechanisms/grid-source.rkt" "../rally/private/elements/grid-view.rkt"
         "../rally/private/runtime/display-list.rkt" "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt")

(define (source rows cols)
  (grid-source #:rows (lambda () rows) #:columns (lambda () cols) #:cell (lambda (r c) (format "~a:~a" r c))))
(define (setup rows cols #:w [w 420] #:h [h 200] #:frozen [frozen 0] #:headings? [headings? #t])
  (define el (grid-view #:source (source rows cols) #:frozen-rows frozen #:headings? headings?))
  (define hl (make-headless el #:width w #:height h #:theme light-theme))
  (headless-frame! hl)
  (values el hl))
(define (pointer! hl type x y) (root-pointer! (headless-root hl) type x y) (headless-frame! hl))
(define (idle? hl) (not (root-next-deadline (headless-root hl))))
;; the thumbs as drawn: rounded rects, the one down the right edge and the one along the bottom
(define (thumbs el)
  (for/list ([op (in-list (element-kept-display-list el))] #:when (eq? (car op) 'fill-rounded-rect))
    (list (list-ref op 2) (list-ref op 3) (list-ref op 4) (list-ref op 5))))
(define (thumb-down el) (for/first ([t (in-list (thumbs el))] #:when (>= (car t) 410)) t))
(define (thumb-across el) (for/first ([t (in-list (thumbs el))] #:when (>= (cadr t) 190)) t))

(test-case "a table that fits has no bars, and its last row and column are in sight"
  (define-values (el hl) (setup 5 3))
  (check-equal? (thumbs el) '())
  (check-true (and (grid-view-cell-rect el 4 2) #t))
  (pointer! hl 'pointer-down 415 100) (pointer! hl 'pointer-up 415 100)
  (check-true (idle? hl)))

(test-case "one row too many: a bar down the right, and the rows shown stop above nothing"
  (define-values (el0 hl0) (setup 5 3))
  (define fit (grid-view-visible-rows el0))
  (define-values (el hl) (setup (add1 fit) 3))
  (check-true (and (thumb-down el) #t))
  (check-false (thumb-across el))
  (check-equal? (grid-view-top el) 0)
  (pointer! hl 'pointer-down 415 190) (pointer! hl 'pointer-up 415 190)
  (define (last-bottom) (rect-bottom (grid-view-cell-rect el fit 0)))
  (check-equal? (last-bottom) 200 "the last row ends at the bottom")
  (pointer! hl 'pointer-down 415 190)
  (check-equal? (last-bottom) 200)
  (check-true (idle? hl) "at the end a held press waits for nothing")
  (pointer! hl 'pointer-up 415 190))

(test-case "the bars take room from the cells: with both, a row and the columns stop short of them"
  (define-values (el hl) (setup 1000 50))
  (check-true (and (thumb-down el) (thumb-across el) #t))
  (define-values (plain _hl) (setup 5 3))
  (check-true (< (grid-view-visible-rows el) (add1 (grid-view-visible-rows plain))))
  ;; the last row shown ends above the bottom bar
  (define last (grid-view-cell-rect el (sub1 (+ (grid-view-top el) (grid-view-visible-rows el))) 0))
  (check-true (<= (+ (rect-y last) (rect-h last)) 190))
  ;; scrolling to the last cell shows all of it, clear of both bars
  (grid-view-scroll-to! el 999 49) (headless-frame! hl)
  (define c (grid-view-cell-rect el 999 49))
  (check-true (<= (+ (rect-y c) (rect-h c)) 190))
  (check-true (<= (+ (rect-x c) (rect-w c)) 410)))

(test-case "a million rows: the thumb drags from the first to the last, and half way is half way"
  (define-values (el hl) (setup 1000000 3))
  (define t (thumb-down el))
  (pointer! hl 'pointer-down 415 (+ (cadr t) 2))
  (check-equal? (grid-view-top el) 0 "taking hold moves nothing")
  (define tops (for/list ([y (in-range (+ (cadr t) 2) 260 4)]) (pointer! hl 'pointer-move 415 y) (grid-view-top el)))
  (check-equal? tops (sort tops <))
  (check-equal? (rect-bottom (grid-view-cell-rect el 999999 0)) 200)
  (pointer! hl 'pointer-move 415 -50)
  (check-equal? (grid-view-top el) 0)
  (pointer! hl 'pointer-up 415 -50)
  (pointer! hl 'pointer-move 415 150)
  (check-equal? (grid-view-top el) 0 "let go"))

(test-case "the thumb follows the pointer between rows, and what is on screen is what is drawn"
  (define-values (el0 hl0) (setup 5 3))
  (define-values (el hl) (setup (+ 2 (grid-view-visible-rows el0)) 3))
  (define t (thumb-down el))
  (pointer! hl 'pointer-down 415 (+ (cadr t) 2))
  (define-values (stale compared)
    (call-with-replay-check
     (lambda ()
       (define ys (for/list ([y (in-range (+ (cadr t) 2) (+ (cadr t) 30))]) (pointer! hl 'pointer-move 415 y) (cadr (thumb-down el))))
       (check-true (> (length (remove-duplicates ys)) 5) "more places than the two rows it can scroll"))))
  (check-equal? stale '())
  (pointer! hl 'pointer-up 415 100))

(test-case "a press beside the thumb goes a view of rows, and on while it is held, until the thumb is there"
  (define-values (el hl) (setup 200 3))
  (define n (grid-view-visible-rows el))
  (pointer! hl 'pointer-down 415 120)
  (check-equal? (grid-view-top el) (sub1 n))
  (headless-tick! hl 100) (check-equal? (grid-view-top el) (sub1 n))
  (headless-tick! hl 500) (check-equal? (grid-view-top el) (* 2 (sub1 n)))
  (for ([i 100]) (headless-tick! hl (+ 600 (* i 60))))
  (check-true (idle? hl))
  (define t (thumb-down el))
  (check-true (<= (cadr t) 120 (+ (cadr t) (cadddr t))))
  (pointer! hl 'pointer-up 415 120)
  ;; two quick presses are two pages and no edit
  (define at (grid-view-top el))
  (root-pointer! (headless-root hl) 'pointer-down 415 30 #:clicks 2)
  (root-pointer! (headless-root hl) 'pointer-up 415 30 #:clicks 2)
  (headless-frame! hl)
  (check-true (< (grid-view-top el) at))
  (check-false (grid-view-editing? el))
  (check-true (idle? hl)))

(test-case "frozen rows stay: the bar's track is below them, and it scrolls the rows under them"
  (define-values (el hl) (setup 200 3 #:frozen 2))
  (check-equal? (grid-view-top el) 2)
  (define t (thumb-down el))
  (define body-top (rect-y (grid-view-cell-rect el 2 0)))
  (check-true (>= (cadr t) body-top) "the thumb starts below the frozen rows")
  (pointer! hl 'pointer-down 415 (+ (cadr t) 2))
  (pointer! hl 'pointer-move 415 400)
  (pointer! hl 'pointer-up 415 400)
  (check-true (and (grid-view-cell-rect el 0 0) #t))
  (check-equal? (rect-bottom (grid-view-cell-rect el 199 0)) 200)
  ;; a press on the bar beside the headings and the frozen rows is taken, and scrolls nothing
  (define at (grid-view-top el))
  (pointer! hl 'pointer-down 415 5) (pointer! hl 'pointer-up 415 5)
  (check-equal? (grid-view-top el) at)
  (check-true (idle? hl)))

(test-case "the bar along the bottom: drag to the last column and back, page by the columns in view"
  (define-values (el hl) (setup 5 60))
  (check-false (thumb-down el))
  (define t (thumb-across el))
  (pointer! hl 'pointer-down (+ (car t) 2) 195)
  (define lefts (for/list ([x (in-range (+ (car t) 2) 500 4)]) (pointer! hl 'pointer-move x 195) (grid-view-left el)))
  (check-equal? lefts (sort lefts <))
  (check-equal? (rect-right (grid-view-cell-rect el 0 59)) 420 "the last column ends at the right")
  (pointer! hl 'pointer-move -100 195)
  (check-equal? (grid-view-left el) 0)
  (pointer! hl 'pointer-up -100 195)
  (pointer! hl 'pointer-down 300 195) (pointer! hl 'pointer-up 300 195)
  (check-true (> (grid-view-left el) 0))
  (check-true (and (grid-view-cell-rect el 0 (grid-view-left el)) #t))
  (check-true (idle? hl)))

(test-case "the corner between the bars, and a press on a bar, select nothing"
  (define-values (el hl) (setup 1000 50))
  (define before (grid-view-selection el))
  (pointer! hl 'pointer-down 415 195) (pointer! hl 'pointer-up 415 195)
  (pointer! hl 'pointer-down 415 100) (pointer! hl 'pointer-up 415 100)
  (pointer! hl 'pointer-down 200 195) (pointer! hl 'pointer-up 200 195)
  (check-equal? (grid-view-selection el) before)
  (check-true (idle? hl)))

(test-case "the wheel and the keys move the thumbs"
  (define-values (el hl) (setup 1000 50))
  (define a (thumb-down el))
  (root-pointer! (headless-root hl) 'wheel 100 100 #:dy 300) (headless-frame! hl)
  (check-true (> (cadr (thumb-down el)) (cadr a))))

(test-case "a grid scrolls by pixels both ways, under its headings and frozen rows; the keys show the whole cell (#267)"
  (define-values (el hl) (setup 1000 50 #:frozen 1))
  (define (wheel! dx dy)
    (root-pointer! (headless-root hl) 'wheel 100 100 #:dx (/ dx wheel-step) #:dy (/ dy wheel-step)) (headless-frame! hl))
  (define start (grid-view-cell-rect el 1 0))
  (for ([i 40]) (wheel! 1/4 1/8))
  (check-equal? (grid-view-cell-rect el 1 0) (rect-translate start -10 -5))
  (check-equal? (rect-y (grid-view-cell-rect el 0 0)) (- (rect-y start) (rect-h start)) "the frozen row stays")
  (check-equal? (list (grid-view-top el) (grid-view-left el)) '(1 0))
  ;; a press in what shows of a cell is that cell's; under the frozen row it is the frozen row's
  (define (press-at x y) (pointer! hl 'pointer-down x y) (pointer! hl 'pointer-up x y) (grid-view-active-cell el))
  (check-equal? (press-at (+ (rect-x start) 1) (- (rect-y start) 1)) '(0 . 0))
  (check-equal? (rect-x (grid-view-cell-rect el 1 0)) (rect-x start) "selecting it showed the whole column")
  (wheel! 0 5)
  (check-equal? (press-at (+ (rect-x start) 1) (+ (rect-y start) (rect-h start) -4)) '(2 . 0))
  (check-equal? (press-at (+ (rect-x start) 1) (+ (rect-y start) 1)) '(1 . 0))
  (check-equal? (grid-view-cell-rect el 1 0) start "and the whole row")
  (define-values (stale compared) (call-with-replay-check (lambda () (for ([i 12]) (wheel! 7 9)))))
  (check-equal? stale '())
  ;; a column resized before the view leaves the view where it is
  (wheel! 500 0)
  (define c (grid-view-left el)) (define at (grid-view-cell-rect el 1000 c)) (define x (rect-x (grid-view-cell-rect el 0 c)))
  (set-property! el 'column-widths (hash 0 150)) (headless-frame! hl)
  (check-equal? (rect-x (grid-view-cell-rect el 0 c)) x))

(test-case "right to left: the bar is down the left side, and the cells, the pointer and what is told to others keep clear of it (#182)"
  (define-values (el hl) (setup 1000 50))
  (define ltr (grid-view-cell-rect el 0 0))
  (set-property! el 'direction 'rtl) (headless-frame! hl)
  (define cr (grid-view-cell-rect el 0 0))
  (check-equal? cr (rect-translate ltr 10 0))
  (define down (for/first ([t (in-list (thumbs el))] #:when (= (caddr t) 4)) t))
  (check-true (< (car down) 10))
  (check-true (>= (car (thumb-across el)) (rect-x cr)))
  ;; a press on a cell is that cell's, and one on the bar pages
  (for ([c (in-range 3)])
    (define at (grid-view-cell-rect el 1 c))
    (for ([x (list (+ (rect-x at) 1) (- (rect-right at) 8))])
      (pointer! hl 'pointer-down x (+ (rect-y at) 3)) (pointer! hl 'pointer-up x (+ (rect-y at) 3))
      (check-equal? (grid-view-active-cell el) (cons 1 c))))
  (pointer! hl 'pointer-down 5 150) (pointer! hl 'pointer-up 5 150)
  (check-equal? (grid-view-active-cell el) '(1 . 2))
  (check-true (> (grid-view-top el) 0))
  ;; the right edge is a cell's
  (define top (grid-view-top el))
  (pointer! hl 'pointer-down 417 100) (pointer! hl 'pointer-up 417 100)
  (check-equal? (grid-view-top el) top)
  (check-not-equal? (grid-view-active-cell el) '(1 . 2))
  ;; the thumb along the bottom, taken where it is drawn, goes with the pointer
  (grid-view-scroll-to! el top 0) (headless-frame! hl)
  (define t (thumb-across el))
  (pointer! hl 'pointer-down (+ (car t) 2) 195)
  (check-equal? (grid-view-left el) 0 "taking hold moves nothing")
  (pointer! hl 'pointer-move 600 195) (pointer! hl 'pointer-up 600 195)
  (check-equal? (rect-right (grid-view-cell-rect el top 49)) 420 "the last column ends at the right")
  ;; and what is on screen is what is drawn
  (define-values (stale _n) (call-with-replay-check (lambda () (grid-view-scroll-to! el 5 5) (headless-frame! hl))))
  (check-equal? stale '())
  ;; a grid that needs no bar down the side starts at its left edge
  (define-values (small _hl) (setup 3 50))
  (define before (grid-view-cell-rect small 0 0))
  (set-property! small 'direction 'rtl)
  (check-equal? (grid-view-cell-rect small 0 0) before))
