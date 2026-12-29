#lang racket/base
;; A grid cell's text that runs over the empty cells beside it (rally #485), and what a very long text costs (#512). Read from the display list.
(require rackunit racket/list racket/match racket/string
         "../rally/private/base/geom.rkt" "../rally/private/tree/signal.rkt" "../rally/private/runtime/root.rkt" "../rally/private/runtime/display-list.rkt"
         "../rally/private/mechanisms/grid-source.rkt" "../rally/private/mechanisms/accessibility.rkt" "../rally/private/drawing/look.rkt" "../rally/private/drawing/theme.rkt"
         "../rally/private/elements/grid-view.rkt" "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt")

(define font (theme-font light-theme))
(define long "a text that is wider than one cell")       ; between two and four cells of 70
(define (wide s) (let-values ([(w h) (text-size s font)]) w))
(define (overflows? overflow? r c)
  (cond [(procedure? overflow?) (and (overflow? r c) #t)]
        [else (and overflow? #t)]))
(define (styled style overflow? r c)
  (define base (and style (style r c)))
  (define over? (overflows? overflow? r c))
  (cond
    [base (cell-style #:text (cell-style-text base) #:fill (cell-style-fill base) #:wrap? (cell-style-wrap? base)
                      #:vertical-align (cell-style-vertical-align base) #:overflow? over? #:border (cell-style-border base))]
    [else (cell-style #:overflow? over?)]))

(define (grid cells #:rows [rows 30] #:columns [columns 20] #:align [align (lambda (r c) 'start)] #:overflow? [overflow? (lambda (r c) #t)] #:style [style #f]
              #:merges [merges '()] #:loading? [loading? #f] #:revision [revision #f] #:frozen-columns [fc 0] #:frozen-rows [fr 0] #:direction [direction 'ltr])
  (define el
    (grid-view #:source (grid-source #:rows (lambda () rows) #:columns (lambda () columns)
                                     #:cell (lambda (r c) (hash-ref (if (signal? cells) (signal-peek cells) cells) (cons r c) ""))
                                     #:align align #:cell-style (lambda (r c) (styled style overflow? r c))
                                     #:loading? loading? #:revision revision
                                     #:merges (and (pair? merges) (lambda (range) merges)))
               #:column-width 70 #:row-height 24 #:frozen-columns fc #:frozen-rows fr #:direction direction
               #:on-edit (lambda (_e) (void))))
  (define hl (make-headless el #:width 500 #:height 200 #:theme light-theme))
  (root-focus! (headless-root hl) el)
  (headless-frame! hl)
  (values el hl))

;; What is drawn, each with where it is moved and the clip it is drawn in, as (list op dx from to dy).
(define (drawn el)
  (let walk ([ops (element-display-list el)] [dx 0] [from 0] [to 10000] [dy 0])
    (append* (for/list ([op (in-list ops)])
               (match op
                 [(list 'clip x _ w _ inner) (walk inner dx (max from (+ dx x)) (min to (+ dx x w)) dy)]
                 [(list 'translate x y inner) (walk inner (+ dx x) from to (+ dy y))]
                 [_ (list (list op dx from to dy))])))))
;; The texts drawn that start with `start`, as (list string x), of those that show in their clip.
(define (texts el start)
  (for*/list ([d (in-list (drawn el))]
              [found (in-value (match d
                                 [(list (list 'text (list runs _ ...) _ x _ _) dx from to _)
                                  (define s (string-append* (map car runs)))
                                  (and (string-prefix? s start) (< (+ dx x) to) (> (+ dx x (wide s)) from) (list s (+ dx x)))]
                                 [_ #f]))]
              #:when found)
    found))
;; The x of the upright grid lines in the row that r is.
(define (lines el r)
  (define y (rect-y (grid-view-cell-rect el r (grid-view-left el))))
  (sort (remove-duplicates (for*/list ([d (in-list (drawn el))]
                                       [x (in-value (match d [(list (list 'fill-rect _ x at 1 24) dx _ _ dy) #:when (= y (+ at dy)) (+ dx x)] [_ #f]))] #:when x)
                             x))
        <))
(define (left-of el r c) (rect-x (grid-view-cell-rect el r c)))
(define (right-of el r c) (let ([b (grid-view-cell-rect el r c)]) (+ (rect-x b) (rect-w b))))
(define-check (check-near a b) (unless (<= (abs (- a b)) 1) (fail-check (format "~a is not near ~a" a b))))

(test-case "a text shows whole over empty cells, and only the lines that it is over go"
  (define-values (el hl) (grid (hash '(0 . 1) long)))
  (match-define (list (list s x)) (texts el "a text"))
  (check-equal? s long)
  (check-near x (+ (left-of el 0 1) 6))
  (define end (+ x (wide long)))
  (check-equal? (lines el 0) (filter (lambda (l) (or (< l x) (>= l end))) (lines el 1)))
  (check-true (< (length (lines el 0)) (length (lines el 1)))))

(test-case "without #:overflow?, or where it says no, a text is shortened to its cell"
  (for ([overflow? (list #f (lambda (r c) #f))])
    (define-values (el hl) (grid (hash '(0 . 1) long) #:overflow? overflow?))
    (define s (caar (texts el "a ")))
    (check-true (string-suffix? s "…"))
    (check-true (<= (wide s) 58))
    (check-equal? (lines el 0) (lines el 1))))

(test-case "it stops at the next cell that has content, whose text is to come, that is merged, or is being edited"
  (define (shown el) (caar (texts el "a ")))
  (define (stops? s) (and (string-suffix? s "…") (< 58 (wide s) 129)))
  (define-values (full _1) (grid (hash '(0 . 1) long '(0 . 3) "x")))
  (check-true (stops? (shown full)))
  (define-values (loading _2) (grid (hash '(0 . 1) long) #:loading? (lambda (r c) (= c 3))))
  (check-true (stops? (shown loading)))
  (define-values (merged _3) (grid (hash '(0 . 1) long) #:merges (list (grid-range 0 3 1 4))))
  (check-true (stops? (shown merged)))
  (define-values (edited hl) (grid (hash '(0 . 1) long)))
  (grid-view-select! edited '(cell 0 3)) (grid-view-begin-edit! edited "") (headless-frame! hl)
  (check-true (stops? (shown edited)))
  (define-values (wrapped _5) (grid (hash '(0 . 1) long) #:style (lambda (r c) (cell-style #:wrap? #t))))
  (check-equal? (lines wrapped 0) (lines wrapped 1) "wrapped text stays in its cell"))

(test-case "a merged cell's own text stays in it"
  (define-values (el hl) (grid (hash '(0 . 1) long) #:merges (list (grid-range 0 1 1 1))))
  (check-true (string-suffix? (caar (texts el "a ")) "…")))

(test-case "it goes the way it is aligned, and one in the middle is moved in where there is no room"
  (define-values (el hl) (grid (hash '(0 . 5) long '(1 . 3) long '(2 . 0) long) #:align (lambda (r c) (if (= r 0) 'end 'center))))
  (match-define (list (list a ax) (list b bx) (list c cx)) (texts el "a "))
  (check-equal? (list a b c) (list long long long))
  (check-near (+ ax (wide long)) (- (right-of el 0 5) 6))
  (check-near (+ bx (/ (wide long) 2)) (+ (left-of el 1 3) 35))
  (check-near cx (+ (left-of el 2 0) 6)))

(test-case "a text from a cell that has scrolled out of view goes on into it, from either side"
  (define-values (el hl) (grid (hash '(0 . 1) long '(1 . 9) long) #:align (lambda (r c) (if (= r 1) 'end 'start))))
  (define x (cadar (texts el "a ")))
  (check-equal? (length (texts el "a ")) 1 "the other begins right of the view")
  (check-false (grid-view-cell-rect el 1 9))
  (grid-view-scroll-to! el 0 8) (headless-frame! hl)
  (define by (- (left-of el 3 (add1 (grid-view-left el))) (+ 70 (left-of el 3 (grid-view-left el)))))
  (check-near by 0)
  (check-equal? (map car (texts el "a ")) (list long long))
  (check-false (grid-view-cell-rect el 0 1) "its cell is out of view")
  (define x2 (cadar (texts el "a ")))
  (check-true (< x2 x)))

(test-case "a text over the edge of the frozen columns shows in both parts, each where that part is"
  (define-values (el hl) (grid (hash '(0 . 0) long) #:frozen-columns 1 #:frozen-rows 1))
  (check-equal? (remove-duplicates (map cadr (texts el "a "))) (list (cadar (texts el "a "))) "not scrolled, the parts are one text")
  (define x (cadar (texts el "a ")))
  (grid-view-scroll-to! el 0 7) (headless-frame! hl)
  (define xs (map cadr (texts el "a ")))
  (check-not-false (member x xs) "the frozen part stays")
  (check-true (andmap (lambda (v) (<= v x)) xs)))

(test-case "where a window is read from the right the cells and their texts go as they do elsewhere"
  (define hebrew "\u05E2\u05D1\u05E8\u05D9\u05EA \u05D0\u05E8\u05D5\u05DB\u05D4 \u05DE\u05D0\u05D5\u05D3 \u05E9\u05E8\u05E6\u05D4")
  (define-values (el hl) (grid (hash '(0 . 1) hebrew) #:direction 'rtl))
  (match-define (list (list s x)) (texts el "\u05E2"))
  (check-equal? s hebrew)
  (check-near x (+ (left-of el 0 1) 6)))

(test-case "a cell covered by a text stays a cell: to a click and to a screen reader"
  (define-values (el hl) (grid (hash '(0 . 1) long)))
  (headless-click! hl (+ 5 (left-of el 0 2)) (+ 5 (rect-y (grid-view-cell-rect el 0 2))))
  (check-equal? (grid-view-active-cell el) '(0 . 2))
  (define (cells ns) (append* (for/list ([n (in-list ns)] #:when (accessibility-node? n)) (cons n (cells (accessibility-node-children n))))))
  (define (node c) (findf (lambda (n) (let ([e (accessibility-node-extras n)]) (and (equal? (assq 'row-index e) '(row-index . 0)) (equal? (assq 'column-index e) (cons 'column-index c)))))
                          (cells (accessibility-nodes el))))
  (check-equal? (accessibility-node-value (node 1)) long)
  (check-equal? (accessibility-node-value (node 2)) ""))

(test-case "a change of the data is followed"
  (define cells (signal (hash '(0 . 1) long)))
  (define-values (el hl) (grid cells #:revision cells))
  (check-equal? (caar (texts el "a ")) long)
  (signal-update! cells (lambda (h) (hash-set h '(0 . 2) "x"))) (headless-frame! hl)
  (check-true (string-suffix? (caar (texts el "a ")) "…"))
  (signal-update! cells (lambda (h) (hash-remove h '(0 . 2)))) (headless-frame! hl)
  (check-equal? (caar (texts el "a ")) long))

(test-case "a row of many columns is read some way beyond the view, once"
  (define asked 0)
  (define el (grid-view #:source (grid-source #:rows (lambda () 5) #:columns (lambda () 16000)
                                              #:cell (lambda (r c) (set! asked (add1 asked)) "")
                                              #:cell-style (lambda (r c) (cell-style #:overflow? #t)))
                        #:column-width 70))
  (define hl (make-headless el #:width 500 #:height 200 #:theme light-theme))
  (headless-frame! hl)
  (check-true (< asked 1500) (format "asked ~a times" asked))
  (set! asked 0)
  (headless-paint-all! hl)
  (check-true (< asked 250) (format "asked ~a times, painted again" asked)))

(test-case "a very long text costs what its room does (#512)"
  (define huge (string-append* (for/list ([i (in-range 6000)]) (format "~a, " i))))
  (define (time-of thunk) (define-values (_v cpu real gc) (time-apply thunk '())) (- cpu gc))
  (define cut #f)
  (check-true (< (time-of (lambda () (set! cut (fit-text huge 100 font)))) 200) "only a beginning is laid out")
  (check-true (and (string-suffix? cut "…") (<= (wide cut) 100)))
  (check-true (string-prefix? huge (substring cut 0 (sub1 (string-length cut)))))
  ;; the cut is where it is in a text that is laid out whole
  (check-equal? cut (fit-text (substring huge 0 200) 100 font))
  (define some (substring huge 0 2000))
  (check-equal? (fit-text some (wide some) font) some "one that fits is whole")
  (check-equal? (text-width some 100000 font) (wide some))
  (check-true (> (text-width some 100 font) 100))
  (check-equal? (fit-text huge 0 font) ""))
