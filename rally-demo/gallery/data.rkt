#lang racket/base
;; The gallery's pages of data: lists, trees and the data grid. Each shows far more rows than fit, since only those in
;; view are made.
(require racket/contract/base racket/list racket/string racket/set "../../rally/main.rkt" "../../rally/transfer.rkt" "../../rally/grid.rkt" "../../rally/element.rkt" (only-in "../../rally/test.rkt" headless-click! headless-down! headless-frame! headless-key! headless-move! headless-resize! headless-right-click! headless-root headless-up! root-focus! root-focused)
         "page.rkt" "../../rally/element.rkt")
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
  (define several (signal (set)))     ; the keys of the rows chosen: Shift or the shortcut modifier with a click
  ;; What other toolkits call a filter model: the people a search keeps, as items that follow the search. The list
  ;; is told what left and what came, so it keeps its selection and its place.
  (define keep?
    (signal-map (lambda (q)
                  (define rx (regexp (string-append "(?i:" (regexp-quote q) ")")))
                  (if (string=? q "") (lambda (p) #t) (lambda (p) (regexp-match? rx (person-name p)))))
                query))
  (define found (items-filter keep? people))
  ;; What other toolkits call a sort model: a click on a heading sets the order, a signal, and the people found are
  ;; sorted by it. The list shows the mark and keeps its selection.
  (define sorted (signal (cons 2 'ascending)))
  (define less?
    (signal-map (lambda (by)
                  (define before? (case (car by)
                                    [(0) (lambda (a b) (string<? (person-name a) (person-name b)))]
                                    [(1) (lambda (a b) (string<? (person-city a) (person-city b)))]
                                    [else (lambda (a b) (< (person-number a) (person-number b)))]))
                  (if (eq? (cdr by) 'ascending) before? (lambda (a b) (before? b a))))
                sorted))
  (define in-order (items-sort less? found))
  (define source (list-source in-order #:key person-number #:label person-name
                              #:cells (lambda (p) (list (person-city p) (number->string (person-number p))))))
  (column #:gap 8 #:grow 1
          (row #:gap 8 #:align 'center
               (text-field query #:key 'filter #:name "Filter" #:placeholder "Filter by name" #:width 240
                           #:on-change (lambda (s) (signal-set! query s)))
               (text (signal-map (lambda (_) (string-append (count-text (items-count found)) " rows")) (items-revision found))
                     #:key 'count #:style-class 'secondary)
               (text (signal-map (lambda (p o)
                                   (cond [o (format "Opened ~a" (person-name o))]
                                         [p (format "~a, ~a" (person-name p) (person-city p))]
                                         [else "Nothing chosen"]))
                                 chosen opened)
                     #:key 'chosen)
               (text (signal-map (lambda (ks) (if (> (set-count ks) 1) (format "~a chosen" (count-text (set-count ks))) "")) several)
                     #:key 'several #:style-class 'secondary))
          (list-view #:key 'list #:grow 1 #:name "People" #:source source #:columns '(("Name" #f) ("City" 160) ("Number" 90 end))
                     #:empty "No one has that name"
                     #:selection 'many #:selected-keys several #:on-select-keys (lambda (ks) (signal-set! several ks))
                     #:sorted sorted #:on-sort (lambda (column direction) (signal-set! sorted (cons column direction)))
                     #:on-select (lambda (p) (with-transaction (signal-set! opened #f) (signal-set! chosen p)))
                     #:on-activate (lambda (p) (signal-set! opened p)))))

(define lists
  (page 'lists "Lists" #:icon 'navigation #:about "100,000 people in columns: scroll, filter, press a heading to sort, choose with the keyboard or by typing a name, and several with Shift or the shortcut key. Copy takes the chosen rows, for a spreadsheet too."
        #:view lists-view
        #:exercise (exercise "Scroll five rows with the wheel"
                             (lambda (el r) (define l (part el 'list)) (lambda (i) (wheel! r l 7))))
        #:checks
        (list
         (check "only the rows in view are told to a screen reader"
                (lambda (hl el)
                  (expect "all of them are there" (rows-count (list-view-rows (part el 'list))) person-count)
                  (expect "few are in view" (< 5 (list-view-visible-rows (part el 'list)) 40) #t)))
         (check "a reader reaches row 100, from each row to the next"
                (lambda (hl el)
                  (define l (part el 'list))
                  (define (row n) (findf (lambda (k) (equal? (cond [(assq 'position (accessibility-node-extras k)) => cdr] [else #f]) n))
                                         (accessibility-node-children (car (accessibility-nodes l)))))
                  (for ([n (in-range 1 101)])
                    (define node (row n))
                    (expect "it has a node" (and node #t) #t)
                    ((hash-ref (accessibility-node-actions node) 'scroll-into-view) #f)
                    (headless-frame! hl))
                  (define b (accessibility-node-bounds (row 100)))
                  (expect "in view" (<= (rect-bottom b) (rect-bottom (element-absolute-bounds l))) #t)))
         (check "the scroll bar's thumb, dragged down, reaches the last person"
                (lambda (hl el)
                  (define l (part el 'list))
                  (define b (element-absolute-bounds l))
                  (define x (- (rect-right b) 4))
                  (headless-down! hl x (+ (rect-y b) (rect-y (list-view-row-rect l 0)) 6))
                  (headless-move! hl x (+ (rect-bottom b) 20)) (headless-up! hl x (+ (rect-bottom b) 20))
                  (expect "at the end" (rect-bottom (list-view-row-rect l (sub1 person-count))) (- (rect-h b) 4))))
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
         (check "a press on a heading sorts by it, and again the other way; the chosen row stays chosen"
                (lambda (hl el)
                  (define l (part el 'list))
                  (define b (element-absolute-bounds l))
                  (define (first-name) (person-name (source-row-item (rows-ref (list-view-rows l) 0))))
                  (headless-click! hl (+ (rect-x b) 20) (+ (rect-y b) 30))
                  (define chosen (said el 'chosen))
                  (headless-click! hl (+ (rect-x b) 30) (+ (rect-y b) 8))
                  (expect "sorted by name" (property l 'sorted) (cons 0 'ascending))
                  (expect "an A first" (string-prefix? (first-name) "A") #t)
                  (headless-click! hl (+ (rect-x b) 30) (+ (rect-y b) 8))
                  (expect "the other way" (property l 'sorted) (cons 0 'descending))
                  (expect "no A first" (string-prefix? (first-name) "A") #f)
                  (expect "still chosen" (said el 'chosen) chosen)))
         (check "the keyboard sorts too: Up from the first row, Right to the next heading, Space"
                (lambda (hl el)
                  (define l (part el 'list))
                  (focus-on! hl l) (headless-key! hl 'home) (headless-key! hl 'up)
                  (headless-key! hl 'left) (headless-key! hl 'left) (headless-key! hl 'right)
                  (headless-key! hl #\space)
                  (expect "sorted by city" (car (property l 'sorted)) 1)))
         (check "Shift with Down chooses a second row, and the shortcut with A all of them"
                (lambda (hl el)
                  (define l (part el 'list))
                  (define b (element-absolute-bounds l)) (define r0 (list-view-row-rect l 0))
                  (headless-click! hl (+ (rect-x b) 20) (+ (rect-y b) (rect-y r0) (/ (rect-h r0) 2)))
                  (headless-key! hl 'down #:mods '(shift))
                  (expect "two" (said el 'several) "2 chosen")
                  (headless-key! hl #\a #:mods (list (if (eq? (current-key-os) 'macosx) 'meta 'control)))
                  (expect "all" (said el 'several) "100,000 chosen")))
         (check "Copy takes the chosen rows, with a tab between the columns"
                (lambda (hl el)
                  (call-with-own-clipboard
                   (lambda ()
                     (define l (part el 'list))
                     (focus-on! hl l) (headless-key! hl 'home) (headless-key! hl 'down #:mods '(shift))
                     (headless-key! hl #\c #:mods (list (if (eq? (current-key-os) 'macosx) 'meta 'control)))
                     (define copied #f)
                     (request-clipboard-text (lambda (s) (set! copied s)))   ; the check's own clipboard answers at once
                     (expect "two lines" copied
                             (string-join (for/list ([i 2]) (define p (source-row-item (rows-ref (list-view-rows l) i)))
                                            (string-join (list (person-name p) (person-city p) (number->string (person-number p))) "\t"))
                                          "\n"))))))
         (check "End goes to the last of 100,000, and the wheel comes back"
                (lambda (hl el)
                  (define l (part el 'list))
                  (focus-on! hl l) (headless-key! hl 'end)
                  (define top (list-view-top l))
                  (expect "scrolled to the end" (> top (- person-count 60)) #t)
                  (wheel! (headless-root hl) l -20) (headless-frame! hl)
                  (expect "the wheel scrolls" (< (list-view-top l) top) #t)))
         (check "typing a name goes to it"
                (lambda (hl el)
                  (focus-on! hl (part el 'list)) (type! hl "alan")
                  (expect "Alan" (string-prefix? (said el 'chosen) "Alan") #t)))
         (check "the filter keeps the matching rows and says when none do"
                (lambda (hl el)
                  (focus-on! hl (part el 'filter)) (type! hl "turing")
                  (define rows (list-view-rows (part el 'list)))
                  (expect "fewer rows" (< 0 (rows-count rows) person-count) #t)
                  (expect "a match" (string-suffix? (person-name (source-row-item (rows-ref rows 0))) "Turing") #t)
                  (type! hl "zz")
                  (expect "none" (said el 'count) "0 rows"))))))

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

(define (node-kind n) (if (leaf? n) "File" "Folder"))
(define (node-depth n) (number->string (length n)))

(define (trees-view)
  (define chosen (signal "Nothing chosen"))
  (column #:gap 8 #:grow 1
          (text chosen #:key 'chosen)
          (tree '(("Documents") ("Pictures") ("Projects")) node-children #:key 'tree #:grow 1 #:name "Files"
                #:label car #:leaf? leaf? #:icon (lambda (n) (if (leaf? n) 'document 'folder))
                #:cells (lambda (n) (list (node-kind n) (node-depth n)))
                #:columns '(("Name" #f) ("Kind" 80) ("Depth" 60 end))
                #:on-select (lambda (n) (signal-set! chosen (path-text n))))))

(define trees
  (page 'trees "Trees" #:icon 'folder #:about "Folders within folders, with a kind and a depth beside each name. Each folder is read only when it is opened. Right opens, Left closes."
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
                  (focus-on! hl t) (headless-key! hl 'down)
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
                  (expect "open" (rows-count (list-view-rows t)) 23)))
         (check "a tree with columns shows each item's kind and depth"
                (lambda (hl el)
                  (define t (part el 'tree))
                  (define src (property t 'source))
                  (expect "kind" (source-cells src '("Documents")) '("Folder" "1"))
                  (expect "heading" (map car (property t 'columns)) '("Name" "Kind" "Depth")))))))

;; ---- the data grid ----------------------------------------------------------------------------------

(define grid-rows 100000) (define grid-columns 52)
(define months '#("January" "February" "March" "April" "May" "June"))
(define (cell-at edits r c)
  (hash-ref edits (cons r c)
            (lambda ()
              (cond [(zero? r) (cond [(zero? c) "Item"] [else (format "~a ~a" (pick months (sub1 c)) (+ 2020 (quotient (sub1 c) 6)))])]
                    [(zero? c) (format "Item ~a" r)]
                    [else (number->string (modulo (* r (+ c 7)) 9973))]))))

(define (with-commas s) (if (regexp-match? #px"^[1-9][0-9]{3,8}$" s) (count-text (string->number s)) s))

(define (grid-page-view)
  ;; what a person has changed: (row . column) -> text. The source's #:revision is that signal: the grid follows it.
  (define edits (signal (hash)))
  (define source
    (grid-source #:rows (lambda () grid-rows) #:columns (lambda () grid-columns)
                 ;; a number is shown as 9,972 and edited as 9972
                 #:cell (lambda (r c) (with-commas (cell-at (signal-peek edits) r c)))
                 #:cell-edit-text (lambda (r c) (cell-at (signal-peek edits) r c))
                 #:cell-kind (lambda (r c) (cond [(zero? r) 'header] [(zero? c) 'row-header] [else 'plain]))
                 #:align (lambda (r c) (if (or (zero? r) (zero? c)) 'start 'end))
                 #:editable? (lambda (r c) (positive? r))
                 #:revision edits))
  (define (put! range s)
    (signal-update! edits (lambda (h) (for/fold ([h h]) ([rc (in-list (grid-range-cells range))]) (hash-set h rc s)))))
  (column #:gap 8 #:grow 1
          (text (signal-map (lambda (h) (format "~a cells, ~a changed" (count-text (* grid-rows grid-columns)) (hash-count h))) edits)
                #:key 'count #:style-class 'secondary)
          (data-grid #:grow 1 #:name "Sales" #:source source #:frozen-rows 1
                     #:on-edit (lambda (e) (put! (cell-edit-range e) (cell-edit-text e)))
                     #:on-clear (lambda (range) (put! range "")))))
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
                  (focus-on! hl g) (grid-view-select! g '(cell 2 3)) (headless-frame! hl)
                  (type! hl "42") (headless-key! hl 'enter)
                  (expect "the cell" (grid-source-cell (property g 'source) 2 3) "42")
                  (expect "the next is active" (grid-view-active-cell g) '(3 . 3))
                  (expect "counted" (said el 'count) "5,200,000 cells, 1 changed")))
         (check "Escape leaves a cell as it was"
                (lambda (hl el)
                  (define g (the-grid el))
                  (define before (grid-source-cell (property g 'source) 2 3))
                  (focus-on! hl g) (grid-view-select! g '(cell 2 3)) (headless-frame! hl)
                  (type! hl "42") (headless-key! hl 'escape)
                  (expect "the cell" (grid-source-cell (property g 'source) 2 3) before)))
         (check "a number is shown with commas and edited without them"
                (lambda (hl el)
                  (define g (the-grid el))
                  (focus-on! hl g) (grid-view-select! g '(cell 2 3)) (headless-frame! hl)
                  (type! hl "1234567") (headless-key! hl 'enter)
                  (expect "shown" (grid-source-cell (property g 'source) 2 3) "1,234,567")
                  (grid-view-select! g '(cell 2 3)) (grid-view-begin-edit! g)
                  (expect "edited" (grid-view-draft g) "1234567")))
         (check "Shift and the arrows choose several cells, and Delete empties them"
                (lambda (hl el)
                  (define g (the-grid el))
                  (focus-on! hl g) (grid-view-select! g '(cell 1 1)) (headless-frame! hl)
                  (headless-key! hl 'down #:mods '(shift)) (headless-key! hl 'right #:mods '(shift))
                  (headless-key! hl 'delete)
                  (expect "four" (said el 'count) "5,200,000 cells, 4 changed")))
         (check "it scrolls to the last row"
                (lambda (hl el)
                  (define g (the-grid el))
                  (grid-view-scroll-to! g (sub1 grid-rows) 0) (headless-frame! hl)
                  (expect "at the end" (> (grid-view-top g) (- grid-rows 60)) #t))))
        #:gaps '()))

;; ---- a table whose columns move and whose rows are added --------------------------------------------------

;; columns: the titles, in the order shown, no two the same. rows: hashes, title -> text; a title that is not there is an empty cell.
(struct table (columns rows) #:transparent)
(define (table-cell t r title) (hash-ref (list-ref (table-rows t) r) title ""))

;; The columns from first to last go before the one at before, which is one past the last at the end.
(define (move-columns t first last before)
  (define titles (table-columns t))
  (define moved (drop (take titles (add1 last)) first))
  (define-values (left right) (split-at titles before))
  (struct-copy table t [columns (append (remove* moved left) moved (remove* moved right))]))
(define (sort-by t title)
  (struct-copy table t [rows (sort (table-rows t) string<? #:key (lambda (row) (hash-ref row title "")))]))
(define (delete-column t title)
  (struct-copy table t [columns (remove title (table-columns t))]))
(define (add-row t title s)
  (struct-copy table t [rows (append (table-rows t) (list (hash title s)))]))
(define (put-text t range s)
  (define titles (table-columns t))
  (struct-copy table t
               [rows (for/list ([row (in-list (table-rows t))] [r (in-naturals)])
                       (for/fold ([row row]) ([title (in-list titles)] [c (in-naturals)] #:when (grid-range-contains? range r c))
                         (hash-set row title s)))]))

(define books
  (table '("Title" "Author" "Year")
         (list (hash "Title" "Persuasion" "Author" "Jane Austen" "Year" "1817")
               (hash "Title" "Middlemarch" "Author" "George Eliot" "Year" "1871")
               (hash "Title" "Dracula" "Author" "Bram Stoker" "Year" "1897")
               (hash "Title" "Kim" "Author" "Rudyard Kipling" "Year" "1901"))))

(define (table-page-view)
  (define now (signal books))
  (define (change! f . args) (signal-update! now (lambda (t) (apply f t args))))
  (define (title-at c) (list-ref (table-columns (signal-peek now)) c))
  (define source
    (grid-source #:rows (lambda () (length (table-rows (signal-peek now)))) #:columns (lambda () (length (table-columns (signal-peek now))))
                 #:column-label title-at
                 #:cell (lambda (r c) (table-cell (signal-peek now) r (title-at c)))
                 #:revision now))
  (column #:gap 8 #:grow 1
          (row #:gap 8 #:align 'center
               (button "Start again" #:key 'reset #:action (lambda () (signal-set! now books)))
               (text (signal-map (lambda (t) (format "~a books, by ~a" (length (table-rows t)) (string-join (table-columns t) ", "))) now) #:key 'count))
          (text "Click a heading, then drag it. A right click on it has its menu. Type in the line under the last book to add one."
                #:style-class 'secondary)
          (data-grid #:grow 1 #:name "Books" #:source source #:column-width 160
                     #:on-edit (lambda (e) (change! put-text (cell-edit-range e) (cell-edit-text e)))
                     #:on-clear (lambda (range) (change! put-text range ""))
                     #:on-column-move (lambda (first last before) (change! move-columns first last before) #t)     ; #f would refuse the move
                     #:column-menu (lambda (c)
                                     (define title (title-at c))
                                     (list (action 'sort-column "Sort" #:run (lambda () (change! sort-by title)))
                                           (action 'delete-column "Delete Column" #:run (lambda () (change! delete-column title))
                                                   #:enabled? (pair? (cdr (table-columns (signal-peek now)))))))
                     #:on-row-add (lambda (c s) (change! add-row (title-at c) s)))))

;; The middle of column c's heading, in the window.
(define (heading-middle g c)
  (define at (element-absolute-bounds g))
  (define cell (grid-view-cell-rect g 0 c))
  (values (+ (rect-x at) (rect-x cell) (/ (rect-w cell) 2)) (+ (rect-y at) (/ (rect-y cell) 2))))

(define table-page
  (page 'table "Table" #:icon 'edit #:about "Columns to drag to another place, a menu on each heading, and a line that takes a new row."
        #:view table-page-view
        #:checks
        (list
         (check "a chosen column is dragged by its heading past the next"
                (lambda (hl el)
                  (define g (the-grid el))
                  (define-values (x y) (heading-middle g 0)) (define-values (x1 _y) (heading-middle g 1))
                  (define to (+ x1 40))     ; past the middle of the second
                  (headless-click! hl x y)
                  (headless-down! hl x y) (headless-move! hl (+ x 8) y) (headless-move! hl to y) (headless-up! hl to y) (headless-frame! hl)
                  (expect "the order" (said el 'count) "4 books, by Author, Title, Year")
                  (expect "still selected" (cdr (grid-view-active-cell g)) 1)
                  (expect "the cells went with it" (grid-source-cell (property g 'source) 0 1) "Persuasion")))
         (check "a right click on a heading has a menu, whose Sort sorts by that column"
                (lambda (hl el)
                  (define g (the-grid el))
                  (define-values (x y) (heading-middle g 1))
                  (headless-right-click! hl x y) (headless-frame! hl)
                  (headless-key! hl 'home) (headless-key! hl 'enter) (headless-frame! hl)
                  (expect "the first author" (grid-source-cell (property g 'source) 0 1) "Bram Stoker")))
         (check "text typed in the line under the last row adds a row"
                (lambda (hl el)
                  (define g (the-grid el))
                  (focus-on! hl g) (grid-view-select! g '(cell 3 0)) (headless-key! hl 'down) (headless-frame! hl)
                  (type! hl "Emma") (headless-key! hl 'enter) (headless-frame! hl)
                  (expect "counted" (said el 'count) "5 books, by Title, Author, Year")
                  (expect "the title" (grid-source-cell (property g 'source) 4 0) "Emma"))))))

;; ---- rows that are views, over a list that changes ----------------------------------------------------------
;; What other toolkits call a list of custom cells: here a list-view whose #:row gives each row's element, over
;; a mutable-items that the list follows as tasks are added and removed.

(struct task (number title done?) #:transparent)

;; A row of inputs cannot hold a control yet (rally #308), so a row's checkbox is a button with a checkbox's mark.
(define (draw-done g w h look) (draw-check-mark! g w h look #:checked? #t))
(define (draw-open g w h look) (draw-check-mark! g w h look #:checked? #f))
(define (rows-view)
  (define next 4)
  (define tasks (mutable-items (list (task 1 "Write the report" #t) (task 2 "Send it to Ada" #f) (task 3 "Book the room, and ask whether the projector in it works: the last time it did not, and we drew on the window" #f))))
  (define count (signal-map (lambda (_) (items-count tasks)) (items-revision tasks)))
  (define (where t) (for/first ([i (in-range (items-count tasks))] #:when (equal? (task-number (items-ref tasks i)) (task-number t))) i))
  (define (task-row t selected?)
    (row #:gap 8 #:align 'center
         (checkbox "" #:key 'done #:checked? (task-done? t) #:name (string-append "Done: " (task-title t))
                   #:on-change (lambda (on?) (items-set! tasks (where t) (struct-copy task t [done? on?]))))
         (text (task-title t) #:grow 1 #:wrap? #t #:style-class (if (task-done? t) 'secondary #f))
         (button "Remove" #:key 'remove #:name (string-append "Remove: " (task-title t))
                 #:action (lambda () (items-remove! tasks (where t))))))
  (column #:gap 8 #:grow 1
          (row #:gap 8 #:align 'center
               (button "Add a task" #:key 'add
                       #:action (lambda () (items-append! tasks (task next (format "Task ~a" next) #f)) (set! next (add1 next))))
               (text (signal-map (lambda (n) (string-append (count-text n) " tasks")) count) #:key 'count #:style-class 'secondary))
          (list-view #:key 'tasks #:grow 1 #:name "Tasks" #:row-height 'content
                     #:source (list-source tasks #:key task-number #:label task-title)
                     #:row task-row
                     ;; a task is put in another place by dragging it: the list says which row the drop is at
                     ;; and whether before or after it; a drop on a row is refused, so it goes to the nearer edge
                     #:drag-row (lambda (t) (drag (drag-data #:value t #:text (task-title t)) #:actions '(move) #:within-window? #t))
                     #:drop-row (row-drop #:over (lambda (e t place) (and (task? (drag-data-value (drop-event-data e))) (not (eq? place 'on)) 'move))
                                          #:on-drop (lambda (e action t place)
                                                      (define from (where (drag-data-value (drop-event-data e))))
                                                      (define to (+ (where t) (if (eq? place 'after) 1 0)))
                                                      (when from (items-move! tasks from (if (< from to) (sub1 to) to))))))))

(define rows-page
  (page 'rows "Rows as views" #:icon 'navigation
        #:about "A row can hold any elements: here a checkbox, a text and a button. Each is as high as what it holds: make the window narrow, and a long task takes more lines. The list follows its data as tasks come and go. Drag a task to put it elsewhere."
        #:view rows-view
        #:checks
        (list
         (check "adding a task adds a row, and its button removes it"
                (lambda (hl el)
                  (define l (part el 'tasks))
                  (expect "three rows" (length (element-children l)) 3)
                  (define-values (ax ay) (middle (part el 'add)))
                  (headless-click! hl ax ay)
                  (expect "four rows" (length (element-children l)) 4)
                  (expect "the count" (said el 'count) "4 tasks")
                  (define-values (rx ry) (middle (part (last (element-children l)) 'remove)))
                  (headless-click! hl rx ry)
                  (expect "three again" (said el 'count) "3 tasks")))
         (check "a task dragged below another goes after it"
                (lambda (hl el)
                  (define l (part el 'tasks))
                  (define (titles) (for/list ([r (in-list (element-children l))]) (property (second (element-children r)) 'text)))
                  (define first-title (first (titles)))
                  (define b (element-absolute-bounds l))
                  (define r0 (list-view-row-rect l 0)) (define r1 (list-view-row-rect l 1))
                  (define x (+ (rect-x b) 120))
                  (define from (+ (rect-y b) (rect-y r0) (/ (rect-h r0) 2))) (define to (+ (rect-y b) (rect-bottom r1) -4))
                  (headless-down! hl x from) (headless-move! hl (+ x 10) from)
                  (headless-move! hl x to) (headless-up! hl x to)
                  (expect "second now" (second (titles)) first-title)))
         (check "a task whose text takes more lines has a higher row"
                (lambda (hl el)
                  (define l (part el 'tasks))
                  (define (height i) (rect-h (list-view-row-rect l i)))
                  (define-values (short long) (values (height 0) (height 2)))
                  (headless-resize! hl 420 600) (headless-frame! hl)
                  (expect "the short one stays, the long one grows" (list (= (height 0) short) (> (height 2) long)) '(#t #t))))
         (check "a row's checkbox changes its task, and keeps the focus: Space ticks it and Space again unticks it"
                (lambda (hl el)
                  (define (done) (part (second (element-children (part el 'tasks))) 'done))
                  (define was (property (done) 'checked?))
                  (root-focus! (headless-root hl) (done))
                  (headless-key! hl #\space) (headless-frame! hl)
                  (expect "ticked" (property (done) 'checked?) (not was))
                  (expect "the focus" (eq? (root-focused (headless-root hl)) (done)) #t)
                  (headless-key! hl #\space) (headless-frame! hl)
                  (expect "unticked" (property (done) 'checked?) was))))))

(define data-pages (list lists rows-page trees grid-page table-page))
