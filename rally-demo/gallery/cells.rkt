#lang racket/base
;; The gallery's page of a spreadsheet's cells (rally #105): a plan of 100,000 rows with a style for a cell, rows as high as
;; their text or as they were dragged, and cells merged into one.
(require racket/contract/base racket/list racket/set racket/string
         "page.rkt" "../../rally/main.rkt" "../../rally/transfer.rkt" "../../rally/grid.rkt" "../../rally/editor.rkt" "../../rally/element.rkt"
         (only-in "../../rally/draw.rkt" color-with-alpha fill-rounded-rect! gfx-set-smoothing! path stroke-path!)
         (only-in "../../rally/test.rkt" headless-frame! headless-key! shortcut-mod))
(provide (contract-out [cell-pages (listof page?)]))

(define rows 100000) (define columns 16)

;; What the page is about: texts and fills by cell, (row . column); the cells in bold; heights by row; the merged ranges;
;; borders by cell, of those that were given one.
(struct sheet (texts fills bold heights merges borders))
(define title-range (grid-range 0 0 0 4))
(define first-sheet
  (sheet (hash '(0 . 0) "Moving house: what, who and when"
               '(1 . 0) "What" '(1 . 1) "Who" '(1 . 2) "Notes" '(1 . 3) "Cost" '(1 . 4) "Done"
               '(2 . 0) "Upstairs" '(2 . 1) "Ada" '(2 . 2) "Pack the books first: they are heavy, and nobody will miss them for a week." '(2 . 3) "120"
               '(3 . 1) "Grace" '(3 . 2) "The lamps go in the car." '(3 . 3) "0" '(3 . 4) "yes"
               '(4 . 0) "Downstairs" '(4 . 1) "Alan" '(4 . 2) "Ask whether the piano can stay until March, when the new floor is in." '(4 . 3) "480"
               '(5 . 1) "A title that does not fit its column runs over the empty cells beside it" '(5 . 3) "600"
               '(6 . 0) "Van" '(6 . 3) "1250000" '(7 . 0) "Small" '(7 . 3) "90" '(8 . 0) "Large" '(8 . 3) "160")
         (hash '(4 . 3) 'match)
         (set '(4 . 3))
         (hash)
         (list title-range (grid-range 2 0 3 0))
         (hash)))
(define (text-of s r c) (hash-ref (sheet-texts s) (cons r c) (lambda () (if (and (> r 4) (= c 0)) (format "Box ~a" (- r 4)) ""))))

(define heading-line (cell-line #:width 2))
(define box-line (cell-line #:color 'accent))
(define title-style (cell-style #:text (text-style #:weight 'bold #:size 1.4) #:fill 'subtle-pressed
                               #:border (cell-border #:bottom heading-line)))
(define heading-style (cell-style #:text (text-style #:weight 'bold) #:fill 'subtle-hover
                                 #:border (cell-border #:bottom heading-line)))
;; What was said of some cells: each has a mark, and the words are its tooltip.
(define comments (hash '(3 . 1) "Comment: Grace drives" '(4 . 3) "Comment: the piano alone is 300"))
(define total-box (cell-border #:top box-line #:right box-line #:bottom box-line #:left box-line))
(define (total-style border) (cell-style #:text (text-style #:weight 'bold) #:fill 'match #:border border))
;; What is under a heading of its own stands further in; numbers are there whole or not at all.
(define step-style (cell-style #:indent 14))
(define number-style (cell-style #:whole? #t #:vertical-align 'top))
(define total-line (cell-border #:bottom (cell-line #:kind 'double)))
(define total-style-below (cell-style #:whole? #t #:vertical-align 'top #:border total-line))
(define plain-text (text-style))
(define bold-text (text-style #:weight 'bold))
;; One style for each column of an ordinary cell: the notes wrap, and the first column stands at the center.
(define plain-by-column
  (for/vector ([c (in-range columns)])
    (cell-style #:text plain-text #:wrap? (= c 2) #:vertical-align (if (= c 0) 'center 'top))))
(define overflow-style (cell-style #:text plain-text #:wrap? #f #:vertical-align 'top #:overflow? #t))
;; The notes wrap, and stand at the top as what is beside them does.
(define (style-of s r c)
  (cond
    [(= r 0) (and (<= c 4) title-style)]
    [(= r 1) heading-style]
    [(and (= r 5) (= c 3)) (total-style (hash-ref (sheet-borders s) (cons r c) total-box))]
    [else
     (define at (cons r c))
     (define border (hash-ref (sheet-borders s) at #f))
     (define bold? (set-member? (sheet-bold s) at))
     (define fill (hash-ref (sheet-fills s) at #f))
     (define comment (hash-ref comments at #f))
     (cond
       [comment (cell-style #:text (if bold? bold-text plain-text) #:fill fill #:border border #:vertical-align 'top #:whole? (= c 3) #:mark (cell-mark comment))]
       [(and (not bold?) (not fill) (not border) (<= 7 r 8) (= c 0)) step-style]
       [(and (not bold?) (not fill) (not border) (= c 3)) (if (= r 8) total-style-below number-style)]
       [(and (not bold?) (not fill) (not border) (not (and (= r 5) (= c 1)))) (vector-ref plain-by-column c)]
       [(and (not bold?) (not fill) (not border)) overflow-style]
       [else (cell-style #:text (if bold? bold-text plain-text) #:fill fill #:border border
                         #:wrap? (= c 2) #:vertical-align (if (= c 0) 'center 'top)
                         #:overflow? (and (= r 5) (= c 1)))])]))

(define (touches? a b)
  (and (<= (grid-range-top a) (grid-range-bottom b)) (<= (grid-range-top b) (grid-range-bottom a))
       (<= (grid-range-left a) (grid-range-right b)) (<= (grid-range-left b) (grid-range-right a))))
(define (with-texts s cells text) (struct-copy sheet s [texts (for/fold ([h (sheet-texts s)]) ([at (in-list cells)]) (hash-set h at text))]))
(define (split s range) (struct-copy sheet s [merges (filter (lambda (m) (not (touches? m range))) (sheet-merges s))]))
;; range as one cell with the text of its first one; the texts of the others go, so that none is hidden.
(define (merge s range)
  (if (= (grid-range-count range) 1)
      s
      (let ([one (with-texts (split s range) (rest (grid-range-cells range)) "")])
        (struct-copy sheet one [merges (cons range (sheet-merges one))]))))

;; A line round range, over what its cells have inside it.
(define (box s range)
  (define line (cell-line #:width 2 #:color 'accent))
  (for/fold ([s s]) ([at (in-list (grid-range-cells range))])
    (define old (hash-ref (sheet-borders s) at (lambda () (cell-border))))
    (define new
      (cell-border #:top (if (= (car at) (grid-range-top range)) line (cell-border-top old))
                   #:right (if (= (cdr at) (grid-range-right range)) line (cell-border-right old))
                   #:bottom (if (= (car at) (grid-range-bottom range)) line (cell-border-bottom old))
                   #:left (if (= (cdr at) (grid-range-left range)) line (cell-border-left old))))
    (struct-copy sheet s [borders (hash-set (sheet-borders s) at new)])))
(define (no-box s range)
  (struct-copy sheet s [borders (for/fold ([h (sheet-borders s)]) ([at (in-list (grid-range-cells range))]) (hash-remove h at))]))

(define (cells-view)
  (define now (signal first-sheet #:equal? eq?))
  (define (change! f . args) (signal-update! now (lambda (s) (apply f s args))))
  (define source
    (grid-source #:rows (lambda () rows) #:columns (lambda () columns)
                 #:cell (lambda (r c) (text-of (signal-peek now) r c))
                 #:align (lambda (r c) (cond [(= r 0) 'center] [(= c 3) 'end] [else 'start]))
                 #:cell-style (lambda (r c) (style-of (signal-peek now) r c))
                 #:merges (lambda (range) (filter (lambda (m) (touches? m range)) (sheet-merges (signal-peek now))))
                 #:revision now))
  (define grid
    (data-grid #:key 'grid #:grow 1 #:name "Plan" #:source source #:frozen-rows 2 #:frozen-columns 1 #:column-widths (hash 0 110 1 240 2 220)
               ;; a height that was dragged, or as high as what is in the row
               #:row-height (lambda (r) (hash-ref (sheet-heights (signal-peek now)) r 'content))
               #:on-row-resize (lambda (r h) (change! (lambda (s) (struct-copy sheet s [heights (hash-set (sheet-heights s) r h)]))))
               ;; an edit of a range leaves out what a merged cell covers
               #:on-edit (lambda (e) (change! with-texts (grid-source-edit-cells source e) (cell-edit-text e)))
               #:on-clear (lambda (range) (change! with-texts (grid-range-cells range) ""))))
  (define view (data-grid-view grid))
  (define (tool key label f)
    (button label #:key key
            #:action (lambda ()
                       (define range (grid-view-selected-range view))
                       (when range (change! f range)))))
  (define (bold s range)
    (define cells (list->set (grid-range-cells range)))
    (struct-copy sheet s [bold (if (subset? cells (sheet-bold s)) (set-subtract (sheet-bold s) cells) (set-union (sheet-bold s) cells))]))
  (define ((fill color) s range)
    (struct-copy sheet s [fills (for/fold ([h (sheet-fills s)]) ([at (in-list (grid-range-cells range))]) (if color (hash-set h at color) (hash-remove h at)))]))
  (column #:gap 8 #:grow 1
          (row #:gap 8 #:align 'center
               (tool 'merge "Merge cells" merge) (tool 'split "Split cells" split)
               (tool 'bold "Bold" bold) (tool 'fill "Fill" (fill 'match)) (tool 'no-fill "No fill" (fill #f))
               (tool 'box "Border" box) (tool 'no-box "No border" no-box))
          (text "Drag the lower edge of a row's number to make the row higher; a double click there fits it to its text."
                #:style-class 'secondary)
          grid))

;; ---- what the checks do -----------------------------------------------------------------------------

(define (the-grid el) (data-grid-view (part el 'grid)))
(define (at el r c) (grid-source-cell (grid-view-source el) r c))
(define (grid-view-source el) (property (the-grid el) 'source))
;; Selects from one cell to another by the keys.
(define (select-cells! hl el from down right)
  (define g (the-grid el))
  (focus-on! hl g)
  (grid-view-select! g (cons 'cell from))
  (for ([_ (in-range down)]) (headless-key! hl 'down #:mods '(shift)))
  (for ([_ (in-range right)]) (headless-key! hl 'right #:mods '(shift)))
  (headless-frame! hl))
(define (high el r) (rect-h (grid-view-cell-rect (the-grid el) r 1)))
(define (active el) (grid-view-active-cell (the-grid el)))

(define cells-page
  (page 'cells "Spreadsheet cells" #:icon 'document
        #:about "A plan with cells in colours and weights, rows as high as their text, and cells merged into one, over 100,000 rows. The headings and what is to be done stay in place while the rest scrolls. A heading's style draws a line under it; a total has a box; a long title that does not wrap runs over the empty cells beside it. A corner's mark says that a cell has a comment, which shows when the pointer rests on it. Costs that have no room show as ###, and Copy takes the cells to a word processor or a spreadsheet with their looks."
        #:view cells-view
        #:exercise (exercise "scroll" (lambda (el root) (lambda (i) (wheel! root (the-grid el) (if (< (modulo i 60) 30) 1 -1)))))
        #:checks
        (list
         (check "the first column stays where it is while the others scroll under it"
                (lambda (hl el)
                  (define g (the-grid el))
                  (define (x r c) (let ([b (grid-view-cell-rect g r c)]) (and b (rect-x b))))
                  (define before (x 5 0))
                  (grid-view-scroll-to! g 5 (sub1 columns))
                  (headless-frame! hl)
                  (expect "the first column" (x 5 0) before)
                  (expect "the second is out of view" (x 5 1) #f)
                  (expect "the last is in it" (and (x 5 (sub1 columns)) #t) #t)))
         (check "a row is as high as the text that wraps in it"
                (lambda (hl el) (expect "higher than a row of one line" (> (high el 2) (high el 5)) #t)))
         (check "a merged cell is one cell to the keys"
                (lambda (hl el)
                  (select-cells! hl el '(2 1) 0 0)
                  (headless-key! hl 'left)
                  (expect "into it" (active el) '(2 . 0))
                  (headless-key! hl 'down)
                  (expect "out of it below" (active el) '(4 . 0))))
         (check "an edit of several cells hides no value under a merged one"
                (lambda (hl el)
                  (select-cells! hl el '(2 0) 0 1)
                  (type! hl "x") (headless-key! hl 'enter #:mods (list (shortcut-mod)))
                  (expect "the cells" (for*/list ([r '(2 3)] [c '(0 1)]) (at el r c)) '("x" "x" "" "x"))))
         (check "cells are merged and split"
                (lambda (hl el)
                  (select-cells! hl el '(5 1) 1 1)
                  (click! hl (part el 'merge))
                  (define (one) (grid-source-merged-at (grid-view-source el) 6 2))
                  (expect "merged" (one) (grid-range 5 1 6 2))
                  (click! hl (part el 'split))
                  (expect "split" (one) #f)))
         (check "a cell has the style it was given"
                (lambda (hl el)
                  (define (weight) (text-style-weight (cell-style-text (grid-source-cell-style (grid-view-source el) 5 1))))
                  (select-cells! hl el '(5 1) 0 0)
                  (click! hl (part el 'bold))
                  (expect "bold" (weight) 'bold)
                  (click! hl (part el 'bold))
                  (expect "and not" (weight) #f)))
         (check "a border goes round the cells selected, and off again"
                (lambda (hl el)
                  (define (border r c) (cell-style-border (grid-source-cell-style (grid-view-source el) r c)))
                  (select-cells! hl el '(5 1) 1 1)
                  (click! hl (part el 'box))
                  (define (sides b) (map (lambda (side) (and (side b) #t)) (list cell-border-top cell-border-right cell-border-bottom cell-border-left)))
                  (expect "its first cell" (sides (border 5 1)) '(#t #f #f #t))
                  (expect "its last" (sides (border 6 2)) '(#f #t #t #f))
                  (click! hl (part el 'no-box))
                  (expect "none" (border 5 1) #f)))
         (check "a long text goes on over empty cells, and they stay cells"
                (lambda (hl el)
                  (expect "may it" (cell-style-overflow? (grid-source-cell-style (grid-view-source el) 5 1)) #t)
                  (select-cells! hl el '(5 1) 0 0)
                  (headless-key! hl 'right)
                  (expect "the cell beside it" (active el) '(5 . 2))
                  (type! hl "x") (headless-key! hl 'enter)
                  (expect "takes a text of its own" (at el 5 2) "x")))
         (check "cells are copied with their looks"
                (lambda (hl el)
                  (select-cells! hl el '(0 0) 1 4)
                  (headless-key! hl #\c #:mods (list (shortcut-mod)))
                  (define got #f)
                  (request-clipboard '(html) (lambda (form value) (set! got value)))
                  (expect "a table with the merged title" (and got (regexp-match? #rx"<table.*colspan=\"5\"" got)) #t)))
         (check "a cell with a comment says so"
                (lambda (hl el)
                  (define mark (cell-style-mark (grid-source-cell-style (grid-view-source el) 4 3)))
                  (expect "its words" (cell-mark-text mark) "Comment: the piano alone is 300"))))
        #:gaps '()))

;; ---- what a program draws in a cell ------------------------------------------------------------------

;; Projects: how much of each is done, its hours by week and what state it is in. The drawing says the same as the text.
(struct project (name done hours state))
(define names '#("Roof" "Windows" "Heating" "Floors" "Kitchen" "Garden" "Stairs" "Paint"))
(define first-projects
  (for/list ([i (in-range 2000)])
    (project (format "~a ~a" (vector-ref names (modulo i 8)) (add1 (quotient i 8))) (modulo (* i 37) 101)
             (for/list ([week (in-range 12)]) (+ 4 (modulo (* (+ i 3) (+ week 2) 7) 23)))
             (vector-ref '#(on-time late waiting) (modulo (* i 5) 3)))))
(define titles '#("Project" "Done" "Hours by week" "State"))
(define (state-words state) (case state [(on-time) "On time"] [(late) "Late"] [else "Waiting"]))
(define (project-text p c)
  (case c
    [(0) (project-name p)]
    [(1) (format "~a%" (project-done p))]
    [(2) (string-join (map number->string (project-hours p)) ", ")]
    [else (state-words (project-state p))]))

;; A round dot about x, y
(define (fill-dot! g role x y r) (fill-rounded-rect! g (theme-color (current-theme) role) (- x r) (- y r) (* 2 r) (* 2 r) r))
;; A bar behind the number, as long as the number says
(define (bar done)
  (cell-drawing (lambda (g w h look)
                  (define long (* (- w 7) (/ done 100)))
                  (when (> long 0) (fill-rounded-rect! g (color-with-alpha (theme-color (current-theme) 'accent) 0.25) 3 3 long (- h 7) 3)))))
;; A line through the numbers, in the ink of a text; the numbers themselves are what is copied and read aloud
(define (line-of numbers)
  (define-values (low high) (values (apply min numbers) (apply max numbers)))
  (cell-drawing #:text? #f
                (lambda (g w h look)
                  (define step (/ (- w 16) (sub1 (length numbers))))
                  (define (y-of v) (- h 6 (* (- h 12) (/ (- v low) (max 1 (- high low))))))
                  (define places (for/list ([v (in-list numbers)] [i (in-naturals)]) (list (+ 8 (* i step)) (y-of v))))
                  (gfx-set-smoothing! g 'smoothed)
                  (stroke-path! g (hash-ref look 'foreground) 1.5 (path (cons (cons 'move (first places)) (for/list ([at (in-list (rest places))]) (cons 'line at)))) 0 0
                                #:cap 'round #:join 'round)
                  (fill-dot! g 'accent (first (last places)) (second (last places)) 2.5))))
;; A dot before the words, whose style leaves room for it
(define (dot state)
  (cell-drawing (lambda (g w h look)
                  (gfx-set-smoothing! g 'smoothed)
                  (fill-dot! g (case state [(on-time) 'success] [(late) 'error] [else 'text-2]) 12 (/ h 2) 4))))
(define (project-drawing p c) (case c [(1) (bar (project-done p))] [(2) (line-of (project-hours p))] [(3) (dot (project-state p))] [else #f]))
(define after-dot (cell-style #:indent 16))

(define (drawings-view)
  (define projects (mutable-items first-projects))
  (define source
    (items-grid-source projects #:columns 4 #:cell project-text #:column-label (lambda (c) (vector-ref titles c))
                       #:align (lambda (p c) (if (= c 1) 'end 'start))
                       #:cell-style (lambda (p c) (and (= c 3) after-dot))
                       #:cell-drawing project-drawing))
  (column #:gap 8 #:grow 1
          (text "Each drawing says what the cell's text says. Copy takes the text, and a screen reader reads it." #:style-class 'secondary)
          (grid-view #:key 'projects #:grow 1 #:name "Projects" #:source source #:row-height 28 #:column-widths (hash 0 130 1 110 2 220 3 110))))

(define drawings-page
  (page 'cell-drawings "Drawings in cells" #:icon 'document
        #:about "A grid of 2,000 projects in which the program draws: a bar behind a number, a line through twelve numbers in place of their text, and a dot before a word. A drawing takes the ink that the cell's text has, also where it is selected."
        #:view drawings-view
        #:exercise (exercise "scroll" (lambda (el root) (lambda (i) (wheel! root (part el 'projects) (if (< (modulo i 60) 30) 1 -1)))))
        #:checks
        (list
         (check "a cell with a drawing keeps its text"
                (lambda (hl el)
                  (define g (part el 'projects))
                  (focus-on! hl g)
                  (grid-view-select! g '(cell 0 2))
                  (headless-frame! hl)
                  (headless-key! hl #\c #:mods (list (shortcut-mod)))
                  (define got #f)
                  (request-clipboard '(text) (lambda (form value) (set! got value)))
                  (expect "what is copied" got (string-join (map number->string (project-hours (first first-projects))) ", ")))))
        #:gaps '()))

(define cell-pages (list cells-page drawings-page))
