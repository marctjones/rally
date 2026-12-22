#lang racket/base
;; The gallery's pages of data: lists, trees and the data grid. Each shows far more rows than fit, since only those in
;; view are made.
(require racket/contract/base racket/list racket/string
         "page.rkt" "../../element.rkt" "../../geom.rkt" "../../signal.rkt" "../../layout.rkt" "../../item-source.rkt" "../../grid-source.rkt" "../../root.rkt"
         "../../controls/simple.rkt" "../../controls/tree.rkt" "../../controls/data-grid.rkt"
         "../../elements/list-view.rkt" "../../elements/grid-view.rkt" "../../elements/text-field.rkt" "../../host/headless.rkt")
(provide (contract-out [data-pages (listof page?)]))

(define (count-text n) (regexp-replaces (number->string n) '([#px"(\\d)(\\d{3})$" "\\1,\\2"] [#px"(\\d)(\\d{3}),(\\d{3})$" "\\1,\\2,\\3"])))

;; ---- lists ------------------------------------------------------------------------------------------

(struct person (number name city) #:transparent)
(define given '#("Ada" "Grace" "Alan" "Edsger" "Barbara" "Donald" "Frances" "John" "Karen" "Niklaus" "Radia"))
(define family '#("Lovelace" "Hopper" "Turing" "Dijkstra" "Liskov" "Knuth" "Allen" "Backus" "Jones" "Wirth" "Perlman" "Hamilton" "Shannon"))
(define cities '#("London" "New York" "Wilmslow" "Rotterdam" "Los Angeles" "Milwaukee" "Peru" "Zurich" "Boston"))
(define (pick v i) (vector-ref v (modulo i (vector-length v))))
(define person-count 100000)
(define people
  (for/vector #:length person-count ([i (in-range person-count)])
    (person (add1 i) (string-append (pick given i) " " (pick family (quotient i 3))) (pick cities (quotient i 7)))))

(define (lists-view)
  (define query (signal ""))
  (define chosen (signal #f))
  (define opened (signal #f))
  (define found
    (signal-map (lambda (q)
                  (define rx (regexp (string-append "(?i:" (regexp-quote q) ")")))
                  (if (string=? q "") people (for/vector ([p (in-vector people)] #:when (regexp-match? rx (person-name p))) p)))
                query #:equal? eq?))
  (define source
    (signal-map (lambda (ps) (list-source ps #:key person-number #:label person-name
                                          #:cells (lambda (p) (list (person-city p) (number->string (person-number p))))))
                found #:equal? eq?))
  (column #:gap 8 #:grow 1
          (row #:gap 8 #:align 'center
               (text-field query #:key 'filter #:name "Filter" #:placeholder "Filter by name" #:width 240
                           #:on-change (lambda (s) (signal-set! query s)))
               (text (signal-map (lambda (ps) (string-append (count-text (vector-length ps)) " rows")) found) #:key 'count #:style-class 'secondary)
               (text (signal-map (lambda (p o)
                                   (cond [o (format "Opened ~a" (person-name o))]
                                         [p (format "~a, ~a" (person-name p) (person-city p))]
                                         [else "Nothing chosen"]))
                                 chosen opened)
                     #:key 'chosen))
          (list-view #:key 'list #:grow 1 #:name "People" #:source source #:columns '(("Name" #f) ("City" 160) ("Number" 90))
                     #:empty "No one has that name"
                     #:on-select (lambda (p) (with-transaction (signal-set! opened #f) (signal-set! chosen p)))
                     #:on-activate (lambda (p) (signal-set! opened p)))))

(define lists
  (page 'lists "Lists" #:icon 'navigation #:about "100,000 people in columns: scroll, filter, choose with the keyboard or by typing a name."
        #:view lists-view
        #:exercise (exercise "Scroll five rows with the wheel"
                             (lambda (el r) (define l (part el 'list)) (lambda (i) (wheel! r l 7))))
        #:checks
        (list
         (check "only the rows in view are told to a screen reader"
                (lambda (hl el)
                  (expect "all of them are there" (rows-count (list-view-rows (part el 'list))) person-count)
                  (expect "few are in view" (< 5 (list-view-visible-rows (part el 'list)) 40) #t)))
         (check "a click chooses a row, and Down the next"
                (lambda (hl el)
                  (define l (part el 'list))
                  (define b (element-absolute-bounds l)) (define r0 (list-view-row-rect l 0))
                  (headless-click! hl (+ (rect-x b) 20) (+ (rect-y b) (rect-y r0) (/ (rect-h r0) 2)))
                  (expect "the first" (said el 'chosen) "Ada Lovelace, London")
                  (headless-key! hl 'down)
                  (expect "the second" (said el 'chosen) "Grace Lovelace, London")
                  (headless-key! hl 'enter)
                  (expect "Return opens it" (said el 'chosen) "Opened Grace Lovelace")))
         (check "End goes to the last of 100,000, and the wheel comes back"
                (lambda (hl el)
                  (define l (part el 'list))
                  (focus! hl l) (headless-key! hl 'end)
                  (define top (list-view-top l))
                  (expect "scrolled to the end" (> top (- person-count 60)) #t)
                  (wheel! (headless-root hl) l -20) (headless-frame! hl)
                  (expect "the wheel scrolls" (< (list-view-top l) top) #t)))
         (check "typing a name goes to it"
                (lambda (hl el)
                  (focus! hl (part el 'list)) (type! hl "alan")
                  (expect "Alan" (string-prefix? (said el 'chosen) "Alan") #t)))
         (check "the filter keeps the matching rows and says when none do"
                (lambda (hl el)
                  (focus! hl (part el 'filter)) (type! hl "turing")
                  (define rows (list-view-rows (part el 'list)))
                  (expect "fewer rows" (< 0 (rows-count rows) person-count) #t)
                  (expect "a match" (string-suffix? (person-name (source-row-item (rows-ref rows 0))) "Turing") #t)
                  (type! hl "zz")
                  (expect "none" (said el 'count) "0 rows"))))
        #:gaps (list (gap 138 "Rows of different heights") (gap 137 "Rows made of any elements") (gap 153 "Rows that arrive over time")
                     (gap 199 "The last row, when partly shown, is drawn past the list's edge")
                     (gap 191 "The ends of a scroll bar darken as it moves"))))

;; ---- trees ------------------------------------------------------------------------------------------

;; A made-up disk: a node is its path, innermost name first. Its children are made only when it is opened.
(define depth 5)
(define (node-children n)
  (if (or (>= (length n) depth) (string-prefix? (car n) "File"))
      '()
      (append (for/list ([i (in-range 1 11)]) (cons (format "Folder ~a" i) n))
              (for/list ([i (in-range 1 11)]) (cons (format "File ~a.txt" i) n)))))
(define (leaf? n) (or (>= (length n) depth) (string-prefix? (car n) "File")))
(define (path-text n) (string-join (reverse n) " / "))

(define (trees-view)
  (define chosen (signal "Nothing chosen"))
  (column #:gap 8 #:grow 1
          (text chosen #:key 'chosen)
          (tree '(("Documents") ("Pictures") ("Projects")) node-children #:key 'tree #:grow 1 #:name "Files"
                #:label car #:leaf? leaf? #:icon (lambda (n) (if (leaf? n) 'document 'folder))
                #:on-select (lambda (n) (signal-set! chosen (path-text n))))))

(define trees
  (page 'trees "Trees" #:icon 'folder #:about "Folders within folders, each read only when it is opened. Right opens, Left closes."
        #:view trees-view
        #:exercise (exercise "Open or close a folder"
                             (lambda (el r)
                               (define t (part el 'tree))
                               (list-view-select! t '("Documents"))
                               (root-focus! r t)
                               (lambda (i) (press! r (if (even? i) 'right 'left)))))
        #:checks
        (list
         (check "Right opens a folder and goes in; Left comes out and closes it"
                (lambda (hl el)
                  (define t (part el 'tree))
                  (define (count) (rows-count (list-view-rows t)))
                  (focus! hl t) (headless-key! hl 'down)
                  (expect "closed" (count) 3)
                  (headless-key! hl 'right)
                  (expect "open" (count) 23)
                  (headless-key! hl 'right)
                  (expect "inside" (said el 'chosen) "Documents / Folder 1")
                  (headless-key! hl 'left) (headless-key! hl 'left)
                  (expect "closed again" (count) 3)))
         (check "a click on the arrow opens a folder without choosing it"
                (lambda (hl el)
                  (define t (part el 'tree))
                  (define b (element-absolute-bounds t)) (define r0 (list-view-row-rect t 1))
                  (headless-click! hl (+ (rect-x b) 13) (+ (rect-y b) (rect-y r0) (/ (rect-h r0) 2)))
                  (expect "open" (rows-count (list-view-rows t)) 23))))
        #:gaps (list (gap 153 "Branches that load over time") (gap 137 "Rows made of any elements"))))

;; ---- the data grid ----------------------------------------------------------------------------------

(define grid-rows 100000) (define grid-columns 52)
(define months '#("January" "February" "March" "April" "May" "June"))
(define (cell-at edits r c)
  (hash-ref edits (cons r c)
            (lambda ()
              (cond [(zero? r) (cond [(zero? c) "Item"] [else (format "~a ~a" (pick months (sub1 c)) (+ 2020 (quotient (sub1 c) 6)))])]
                    [(zero? c) (format "Item ~a" r)]
                    [else (number->string (modulo (* r (+ c 7)) 9973))]))))

(define (grid-page-view)
  ;; what a person has changed: (row . column) -> text. The grid is told by its #:revision.
  (define edits (signal (hash)))
  (define source
    (grid-source #:rows (lambda () grid-rows) #:columns (lambda () grid-columns)
                 #:cell (lambda (r c) (cell-at (signal-peek edits) r c))
                 #:cell-kind (lambda (r c) (cond [(zero? r) 'header] [(zero? c) 'row-header] [else 'plain]))
                 #:align (lambda (r c) (if (or (zero? r) (zero? c)) 'start 'end))
                 #:editable? (lambda (r c) (positive? r))))
  (define (put! range s)
    (signal-update! edits (lambda (h) (for/fold ([h h]) ([rc (in-list (grid-range-cells range))]) (hash-set h rc s)))))
  (column #:gap 8 #:grow 1
          (text (signal-map (lambda (h) (format "~a cells, ~a changed" (count-text (* grid-rows grid-columns)) (hash-count h))) edits)
                #:key 'count #:style-class 'secondary)
          ;; the grid's keywords go to the grid inside it, #:grow too, so a panel gives it the room
          (grid #:grow 1 #:columns (list (fr 1)) #:rows (list (fr 1))
                (data-grid #:name "Sales" #:source source #:revision edits #:frozen-rows 1
                           #:on-edit (lambda (e) (put! (cell-edit-range e) (cell-edit-text e)))
                           #:on-clear (lambda (range) (put! range ""))))))
(define (the-grid el) (findf grid-view? (element-descendants el)))

(define grid-page
  (page 'grid "Data grid" #:icon 'more-horizontal #:about "5,200,000 cells. Type to change one, drag across several, drag a heading's edge to resize."
        #:view grid-page-view
        #:exercise (exercise "Scroll with the wheel"
                             (lambda (el r) (define g (the-grid el)) (lambda (i) (wheel! r g 5))))
        #:checks
        (list
         (check "typing changes a cell, and Return goes down"
                (lambda (hl el)
                  (define g (the-grid el))
                  (focus! hl g) (grid-view-select! g '(cell 2 3)) (headless-frame! hl)
                  (type! hl "42") (headless-key! hl 'enter)
                  (expect "the cell" (grid-source-cell (property g 'source) 2 3) "42")
                  (expect "the next is active" (grid-view-active-cell g) '(3 . 3))
                  (expect "counted" (said el 'count) "5,200,000 cells, 1 changed")))
         (check "Escape leaves a cell as it was"
                (lambda (hl el)
                  (define g (the-grid el))
                  (define before (grid-source-cell (property g 'source) 2 3))
                  (focus! hl g) (grid-view-select! g '(cell 2 3)) (headless-frame! hl)
                  (type! hl "42") (headless-key! hl 'escape)
                  (expect "the cell" (grid-source-cell (property g 'source) 2 3) before)))
         (check "Shift and the arrows choose several cells, and Delete empties them"
                (lambda (hl el)
                  (define g (the-grid el))
                  (focus! hl g) (grid-view-select! g '(cell 1 1)) (headless-frame! hl)
                  (headless-key! hl 'down #:mods '(shift)) (headless-key! hl 'right #:mods '(shift))
                  (headless-key! hl 'delete)
                  (expect "four" (said el 'count) "5,200,000 cells, 4 changed")))
         (check "it scrolls to the last row"
                (lambda (hl el)
                  (define g (the-grid el))
                  (grid-view-scroll-to! g (sub1 grid-rows) 0) (headless-frame! hl)
                  (expect "at the end" (> (grid-view-top g) (- grid-rows 60)) #t))))
        #:gaps (list (gap 199 "The last row, when partly shown, is drawn past the grid's edge") (gap 201 "The grid's place in a panel is not set by its own keywords")
                     (gap 107 "Move columns by dragging, a menu on headings, a line to add a row") (gap 105 "Merged cells, and a look for one cell")
                     (gap 110 "What a workbook needs: frozen columns, row heights, kinds of value") (gap 108 "VoiceOver's own table commands"))))

(define data-pages (list lists trees grid-page))
