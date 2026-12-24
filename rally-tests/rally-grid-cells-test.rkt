#lang racket/base
;; Spreadsheet cells in the grid (rally #105): rows of different heights, cells with a style, merged cells. Headless.
(require rackunit racket/list
         "../rally/private/base/geom.rkt" "../rally/private/tree/signal.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/grid-source.rkt" "../rally/private/drawing/text-style.rkt" "../rally/private/mechanisms/accessibility.rkt"
         "../rally/private/elements/grid-view.rkt" "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt" "../rally/private/mechanisms/input.rkt")

(define M (shortcut-mod))
(define (sel el) (let ([s (grid-view-selection el)]) (and s (list (grid-selection-row s) (grid-selection-column s) (grid-selection-end-row s) (grid-selection-end-column s)))))
(define (range-of el) (let ([g (grid-view-selected-range el)]) (list (grid-range-top g) (grid-range-left g) (grid-range-bottom g) (grid-range-right g))))
(define (box-of el r c) (let ([b (grid-view-cell-rect el r c)]) (and b (list (rect-x b) (rect-y b) (rect-w b) (rect-h b)))))
(define (key! hl k . mods) (headless-key! hl k #:mods mods))
(define (shown el #:w [w 460] #:h [h 220])
  (define hl (make-headless el #:width w #:height h #:theme light-theme))
  (root-focus! (headless-root hl) el)
  (headless-frame! hl)
  hl)
;; Rows and columns of cells that say where they are, all 100 wide.
(define (places rows columns #:style [style #f] #:merges [merges #f] #:cell [cell (lambda (r c) (format "~a,~a" r c))])
  (grid-source #:rows (lambda () rows) #:columns (lambda () columns) #:cell cell #:cell-style style
               #:merges (and merges (lambda (range) merges))))
;; every node under el, depth first
(define (all-nodes el)
  (let walk ([ns (accessibility-nodes el)])
    (append* (for/list ([n (in-list ns)]) (cons n (walk (filter accessibility-node? (accessibility-node-children n))))))))

;; ---- heights ----------------------------------------------------------------------------------------

(test-case "each row has its own height: where cells are, and what a click is on"
  (define el (grid-view #:source (places 50 3) #:row-height (lambda (r) (if (= r 1) 60 20))))
  (define hl (shown el))
  (define hh (cadr (box-of el 0 0)))
  (check-equal? (map (lambda (r) (- (cadr (box-of el r 0)) hh)) '(0 1 2 3)) '(0 20 80 100))
  (check-equal? (cadddr (box-of el 1 0)) 60)
  (define x (+ 5 (car (box-of el 0 1))))
  (headless-click! hl x (+ hh 75))
  (check-equal? (sel el) '(1 1 1 1))
  (headless-click! hl x (+ hh 81))
  (check-equal? (sel el) '(2 1 2 1)))

(test-case "of 100,000 rows only those in view, or passed on the way, are asked their height"
  (define asked 0)
  (define el (grid-view #:source (places 100000 3) #:row-height (lambda (r) (set! asked (add1 asked)) (+ 20 (modulo r 7)))))
  (define hl (shown el))
  (key! hl 'end M)
  (headless-frame! hl)
  (check-equal? (car (sel el)) 99999)
  (check-not-false (box-of el 99999 2) "the last row is in view")
  (check-true (< asked 5000) (format "asked ~a times" asked))
  (define b (box-of el 99999 2))
  (check-true (<= (+ (cadr b) (cadddr b)) 220) "and whole")
  (key! hl 'home M)
  (check-equal? (grid-view-top el) 0))

(test-case "a row that is taller than those before it leaves the view where it is"
  (define tall (signal (hash)))
  (define el (grid-view #:source (places 1000 2) #:row-height (lambda (r) (hash-ref (signal-peek tall) r 20))))
  (define hl (shown el))
  (grid-view-scroll-to! el 500 0)
  (define top (grid-view-top el)) (define y (cadr (box-of el 500 0)))
  (signal-set! tall (hash 3 200))
  (check-equal? (grid-view-top el) top)
  (check-equal? (cadr (box-of el 500 0)) y))

(test-case "a height that is none is an error that says the row"
  (define el (grid-view #:source (places 5 2) #:row-height (lambda (r) (if (= r 0) 0 20))))
  (check-exn #rx"row-height.*row: 0" (lambda () (grid-view-cell-rect el 4 0))))

(test-case "'content: a row is as high as its wrapped text, and follows the column's width"
  (define long "a text of many words that does not fit in one line of a narrow column")
  (define (grid width)
    (grid-view #:source (places 5 2 #:cell (lambda (r c) (if (and (= r 1) (= c 0)) long "x"))
                                #:style (lambda (r c) (and (= r 1) (= c 0) (cell-style #:wrap? #t))))
               #:row-height 'content #:column-width width))
  (define (high el) (cadddr (box-of el 1 0)))
  (define narrow (grid 100)) (define wide (grid 200))
  (shown narrow) (shown wide)
  (check-true (> (high narrow) (high wide)))
  (check-true (> (high wide) (cadddr (box-of wide 0 0))))
  (check-equal? (cadddr (box-of wide 0 0)) (cadddr (box-of wide 2 0))))

(test-case "a row's edge is dragged in the row numbers, and a double click asks for the height that fits"
  (define told '())
  (define heights (signal (hash)))
  (define el (grid-view #:source (places 9 2) #:row-height (lambda (r) (hash-ref (signal-peek heights) r 30))
                        #:on-row-resize (lambda (r h) (set! told (cons (list r h) told)) (signal-update! heights (lambda (t) (hash-set t r h))))))
  (define hl (shown el))
  (define edge (+ (cadr (box-of el 1 0)) 30))
  (headless-down! hl 5 edge) (headless-move! hl 5 (+ edge 12)) (headless-up! hl 5 (+ edge 12))
  (check-equal? (car told) '(1 42))
  (check-equal? (cadddr (box-of el 1 0)) 42)
  (check-false (grid-view-selection el) "nothing was selected"))

;; ---- styles -----------------------------------------------------------------------------------------

(test-case "a style is a plain value, and a source without one says none"
  (define st (cell-style #:text (text-style #:weight 'bold) #:fill "#ffeeaa" #:wrap? #t #:vertical-align 'top))
  (check-equal? st (cell-style #:text (text-style #:weight 'bold) #:fill "#ffeeaa" #:wrap? #t #:vertical-align 'top))
  (check-equal? (list (cell-style-fill st) (cell-style-wrap? st) (cell-style-vertical-align st)) '("#ffeeaa" #t top))
  (check-false (grid-source-cell-style (places 2 2) 0 0))
  (check-equal? (grid-source-cell-style (places 2 2 #:style (lambda (r c) st)) 0 0) st))

(test-case "styled cells are drawn, selected or not"
  (define styles
    (list (cell-style) (cell-style #:fill 'accent #:text (text-style #:color "#ffffff" #:underline 'line #:strike 'line))
          (cell-style #:wrap? #t #:vertical-align 'bottom #:text (text-style #:background "#ffff00" #:slant 'italic))))
  (define el (grid-view #:source (places 6 3 #:cell (lambda (r c) (if (= r 4) "" "two\nlines of text")) #:style (lambda (r c) (list-ref styles c)))
                        #:selection (grid-selection 1 0 2 2)))
  (check-not-exn (lambda () (headless-paint-all! (shown el)))))

;; ---- merged cells -----------------------------------------------------------------------------------

(define two-by-two (grid-range 1 1 2 2))
(define (merged-grid #:on-edit [on-edit #f] #:on-clear [on-clear #f] #:merges [merges (list two-by-two)] #:frozen [frozen 0] #:rows [rows 8])
  (grid-view #:source (places rows 4 #:merges merges) #:row-height 20 #:on-edit on-edit #:on-clear on-clear #:frozen-rows frozen))

(test-case "a merged cell has one box, and a click anywhere in it is on it"
  (define el (merged-grid))
  (define hl (shown el))
  (define b (box-of el 1 1))
  (check-equal? (cddr b) '(200 40))
  (check-equal? (box-of el 2 2) b)
  (headless-click! hl (+ (car b) 150) (+ (cadr b) 30))
  (check-equal? (sel el) '(1 1 1 1))
  (check-equal? (range-of el) '(1 1 2 2)))

(test-case "an arrow leaves a merged cell on its far side, in the row or column it came by"
  (define el (merged-grid))
  (define hl (shown el))
  (define (go from . keys) (grid-view-select! el (cons 'cell from)) (for ([k (in-list keys)]) (key! hl k)) (sel el))
  (check-equal? (go '(0 2) 'down) '(1 1 1 1))
  (check-equal? (go '(0 2) 'down 'down) '(3 2 3 2))
  (check-equal? (go '(2 0) 'right 'right) '(2 3 2 3))
  (check-equal? (go '(3 2) 'up 'up) '(0 2 0 2))
  (check-equal? (go '(2 3) 'left 'left) '(2 0 2 0))
  (check-equal? (go '(1 1) 'down) '(3 1 3 1) "selected by a click: its first column"))

(test-case "a selection grows until it cuts no merged cell, and every key changes it"
  (define el (merged-grid))
  (define hl (shown el))
  (grid-view-select! el '(cell 0 1))
  (key! hl 'down 'shift)
  (check-equal? (range-of el) '(0 1 2 2))
  (check-equal? (list (car (sel el)) (cadr (sel el))) '(0 1) "the active cell stays")
  (key! hl 'down 'shift)
  (check-equal? (range-of el) '(0 1 3 2) "on from the edge of the range, not from inside the merged cell")
  (key! hl 'up 'shift)
  (check-equal? (range-of el) '(0 1 2 2))
  (key! hl 'up 'shift)
  (check-equal? (range-of el) '(0 1 0 1) "back over all of the merged cell"))

(test-case "what a selection covers is edited without a hidden value, and cleared whole"
  (define edits '()) (define cleared '())
  (define el (merged-grid #:on-edit (lambda (e) (set! edits (cons e edits))) #:on-clear (lambda (g) (set! cleared (cons g cleared)))))
  (define hl (shown el))
  (grid-view-select! el '(cell 0 1))
  (key! hl 'down 'shift)
  (key! hl 'delete)
  (check-equal? cleared (list (grid-range 0 1 2 2)))
  (key! hl #\x) (key! hl 'enter M)
  (check-equal? (cell-edit-range (car edits)) (grid-range 0 1 2 2))
  (check-equal? (grid-source-edit-cells (places 8 4 #:merges (list two-by-two)) (car edits)) '((0 . 1) (0 . 2) (1 . 1))))

(test-case "a merged cell over the edge of the frozen rows is in both parts, also when the rows are scrolled"
  (define el (merged-grid #:merges (list (grid-range 1 1 3 1)) #:frozen 2 #:rows 100))
  (define hl (shown el))
  (define whole (box-of el 1 1))
  (check-equal? (cadddr whole) 60)
  (check-equal? (box-of el 3 1) whole "not scrolled, the parts are one")
  (root-pointer! (headless-root hl) 'wheel 100 100 #:dy 3)
  (headless-frame! hl)
  (headless-paint-all! hl)
  (check-equal? (box-of el 1 1) whole "the frozen part stays"))

(test-case "a screen reader is told one cell, with how many rows and columns it covers"
  (define el (merged-grid))
  (shown el)
  (define (extra n k) (let ([p (assq k (accessibility-node-extras n))]) (and p (cdr p))))
  (define nodes (filter (lambda (n) (extra n 'column-index)) (all-nodes el)))
  (define spans (filter (lambda (n) (extra n 'row-span)) nodes))
  (check-equal? (map (lambda (n) (list (extra n 'row-index) (extra n 'column-index) (extra n 'row-span) (extra n 'column-span) (accessibility-node-value n))) spans)
                '((1 1 2 2 "1,1")))
  (check-equal? (map (lambda (n) (extra n 'description)) spans) (list "Merged cell, 2 \u00D7 2") "in words, as no bridge passes on the numbers")
  (check-false (for/or ([n (in-list nodes)]) (member (accessibility-node-value n) '("1,2" "2,1" "2,2"))) "none of the covered ones"))

(test-case "a merged cell of a thousand rows of other heights has its edges where its rows do, and asks few of them (#497)"
  (define asked 0)
  (define (height r) (set! asked (add1 asked)) (if (even? r) 30 40))
  (define el (grid-view #:source (places 2000 3 #:merges (list (grid-range 500 0 1499 0))) #:row-height height))
  (define hl (shown el))
  (define (bottom b) (+ (cadr b) (cadddr b)))
  (define (show-row! r) (grid-view-scroll-to! el r 1) (headless-frame! hl))
  (show-row! 501)
  (check-equal? (cadr (box-of el 500 0)) (cadr (box-of el 500 1)) "its top is its first row's")
  (show-row! 1499)
  (check-equal? (bottom (box-of el 1499 0)) (bottom (box-of el 1499 1)) "its bottom is its last row's")
  ;; in the middle both edges are far away: it covers the view, and its height is about that of its rows
  (show-row! 1000)
  (set! asked 0)
  (define b (box-of el 1000 0))
  (check-true (< (cadr b) 0)) (check-true (> (bottom b) 220))
  (check-true (< asked 1000) (format "asked ~a times" asked)))
