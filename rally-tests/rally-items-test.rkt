#lang racket/base
;; Items that change (rally #137): a list view follows its data's changes by what changed, so that a
;; change in a long list costs a page of rows, and the rows in view and the selection stay where they are.
(require (only-in "../rally/private/tree/invoker.rkt" current-invoker) rackunit (rename-in rackcheck [property property*]) racket/list
         (only-in "../rally/private/tree/element-author.rkt" [property el-property])
         "../rally/private/base/geom.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/items.rkt" "../rally/private/mechanisms/item-source.rkt" "../rally/private/tree/signal.rkt"
         "../rally/private/mechanisms/accessibility.rkt" "../rally/private/elements/list-view.rkt" "../rally/private/elements/text.rkt"  "../rally/private/elements/button.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/controls/choice.rkt" (only-in "../rally/private/controls/simple.rkt" checkbox) "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt")

(define (shown el w h)
  (define hl (make-headless (column el) #:width w #:height h #:theme light-theme))
  (headless-frame! hl)
  hl)
(define (row-keys rs) (for/list ([i (in-range (rows-count rs))]) (source-row-key (rows-ref rs i))))
(define (names el) (map second (fifth (accessibility-tree el))))

(test-case "one insert into 100,000 rows asks for a page of them, and nothing in view moves"
  (define asked 0)
  (define data (mutable-items (build-vector 100000 values)))
  (define el (list-view #:row-height 20 #:grow 1 #:selected 50004
                        #:source (list-source data #:key (lambda (i) (set! asked (add1 asked)) i)
                                              #:label (lambda (i) (set! asked (add1 asked)) (format "Row ~a" i)))))
  (define hl (shown el 300 200))
  (list-view-scroll-to! el 50009)
  (headless-frame! hl)
  (check-equal? (list-view-top el) 50000)
  (check-equal? (first (names el)) "Row 50000")
  (set! asked 0)
  (items-insert! data 5 'new)
  (headless-frame! hl)
  (check-equal? (list-view-top el) 50001 "the rows in view are the rows that were in view")
  (check-equal? (first (names el)) "Row 50000")
  (check-equal? (el-property el 'selected) 50004)
  (check-equal? (for/list ([row (in-list (fifth (accessibility-tree el)))] #:when (memq 'selected (flatten (fourth row)))) (second row))
                '("Row 50004") "the selected row is still the selected row")
  (check-true (< asked 100) (format "asked the source ~a times" asked))
  ;; a change below the rows in view moves nothing
  (set! asked 0)
  (items-remove! data 90000 10)
  (items-append! data 'last)
  (headless-frame! hl)
  (check-equal? (list-view-top el) 50001)
  (check-equal? (rows-count (list-view-rows el)) 99992)
  (check-true (< asked 100))
  ;; the rows in view removed: the list shows what took their place
  (items-remove! data 49990 40)
  (headless-frame! hl)
  (check-equal? (list-view-top el) 49990)
  (check-equal? (first (names el)) "Row 50029"))

(test-case "a selected key that is no row's is not looked for again at each change, and is found when it arrives"
  (define asked 0)
  (define data (mutable-items (build-vector 100000 values)))
  (define el (list-view #:row-height 20 #:grow 1 #:selected 'absent
                        #:source (list-source data #:key (lambda (i) (set! asked (add1 asked)) i))))
  (define hl (shown el 300 200))
  (set! asked 0)
  (for ([i (in-range 5)]) (items-insert! data 3 (- i)) (items-remove! data 500) (headless-frame! hl))
  (check-true (< asked 500) (format "asked the source ~a times" asked))
  (items-insert! data 2 'absent)
  (items-insert! data 0 'before)
  (headless-frame! hl)
  (check-equal? (for/list ([row (in-list (fifth (accessibility-tree el)))] #:when (memq 'selected (flatten (fourth row)))) (second row))
                '("absent")))

(test-case "data that says only that it changed is read again"
  (struct counter (rev) #:methods gen:items
    [(define (items-count c) (signal-peek (counter-rev c))) (define (items-ref c i) i)
     (define (items-revision c) (counter-rev c))])
  (define c (counter (signal 2)))
  (define el (list-view #:grow 1 #:source (list-source c)))
  (define hl (shown el 200 200))
  (check-equal? (names el) '("0" "1"))
  (signal-set! (counter-rev c) 3)
  (headless-frame! hl)
  (check-equal? (names el) '("0" "1" "2")))

(test-case "the top row moved away: the view stays where it is"
  (define data (mutable-items (range 100)))
  (define el (list-view #:row-height 20 #:grow 1 #:source (list-source data)))
  (define hl (shown el 200 100))
  (list-view-scroll-to! el 44)
  (headless-frame! hl)
  (check-equal? (list-view-top el) 40)
  (items-move! data 40 90)
  (headless-frame! hl)
  (check-equal? (list-view-top el) 40)
  (check-equal? (first (names el)) "41"))

(test-case "a list at its start shows what is put at its start; one scrolled down keeps its place"
  (define data (mutable-items '("b" "c")))
  (define el (list-view #:grow 1 #:source (list-source data)))
  (define hl (shown el 200 200))
  (check-equal? (names el) '("b" "c"))
  (items-insert! data 0 "a")
  (headless-frame! hl)
  (check-equal? (names el) '("a" "b" "c"))
  (items-set! data 1 "B")
  (items-move! data 0 2)
  (headless-frame! hl)
  (check-equal? (names el) '("B" "c" "a"))
  (items-reset! data '("x"))
  (headless-frame! hl)
  (check-equal? (names el) '("x")))

(test-case "the selection follows its item; when the item goes, no row is selected"
  (define data (mutable-items '(a b c d)))
  (define picked '())
  (define el (list-view #:grow 1 #:source (list-source data) #:selected 'c #:on-select (lambda (it) (set! picked (cons it picked)))))
  (define hl (shown el 200 200))
  (root-focus! (headless-root hl) el)
  (items-move! data 2 0)
  (headless-frame! hl)
  (headless-key! hl 'down)
  (check-equal? picked '(a) "Down from c, now the first row, selects the row after it")
  (items-remove! data 1)
  (headless-frame! hl)
  (check-equal? (el-property el 'selected) 'a "the key is the application's to change")
  (headless-key! hl 'down)
  (check-equal? (el-property el 'selected) 'c "with no selected row, Down starts at the top"))

(test-case "a menu, whose rows are measured, is measured again when its data changes"
  (define data (mutable-items '("Open" "Save")))
  (define el (list-view #:role 'menu #:source (list-source data)))
  (define hl (shown el 300 300))
  (define (rect-h* e) (rect-h (element-bounds e)))
  (define h0 (rect-h* el))
  (items-append! data "Close")
  (headless-frame! hl)
  (check-true (> (rect-h* el) h0))
  (check-equal? (names el) '("Open" "Save" "Close")))

(test-case "a tree follows its roots and its open branches"
  (define roots (mutable-items '(src docs)))
  (define in-src (mutable-items '(main)))
  (define src (tree-source roots (lambda (it) (if (eq? it 'src) in-src '()))
                           #:leaf? (lambda (it) (not (eq? it 'src)))))
  (define el (list-view #:grow 1 #:source src #:expanded (hash 'src #t)))
  (define hl (shown el 200 300))
  (check-equal? (names el) '("src" "main" "docs"))
  (items-append! in-src 'util)
  (headless-frame! hl)
  (check-equal? (names el) '("src" "main" "util" "docs"))
  (items-remove! roots 1)
  (headless-frame! hl)
  (check-equal? (names el) '("src" "main" "util"))
  (list-view-expand! el 'src #f)
  (headless-frame! hl)
  (items-append! in-src 'hidden)
  (check-equal? (headless-frame! hl) '() "a closed branch's data is not followed"))

;; ---- a tree's rows by what changed (rally #221) ----------------------------------------------------------------

(test-case "a file that comes into one of many open folders costs that file, and the rows in view stay"
  (define asked 0)
  (define folders (for/hasheqv ([f (in-range 100)]) (values f (mutable-items (for/list ([i (in-range 500)]) (+ 1000 (* f 1000) i))))))
  (define src (tree-source (build-vector 100 values) (lambda (it) (hash-ref folders it '()))
                           #:key (lambda (it) (set! asked (add1 asked)) it) #:leaf? (lambda (it) (>= it 1000))))
  (define el (list-view #:row-height 20 #:grow 1 #:source src #:expanded (for/hash ([f (in-range 100)]) (values f #t))))
  (define hl (shown el 300 200))
  (list-view-scroll-to! el 50300)
  (headless-frame! hl)
  (define top-key (source-row-key (rows-ref (list-view-rows el) (list-view-top el))))
  (define top (list-view-top el))
  (set! asked 0)
  (items-insert! (hash-ref folders 3) 7 999999)
  (headless-frame! hl)
  (check-equal? (list-view-top el) (add1 top))
  (check-equal? (source-row-key (rows-ref (list-view-rows el) (list-view-top el))) top-key)
  (check-true (< asked 200) (format "asked the source ~a times" asked)))

(test-case "a tree tells what happened to its rows: a folder moves with what is open in it"
  (define roots (mutable-items '(a b c)))
  (define in-a (mutable-items '(a1 a2)))
  (define rs (source-rows (tree-source roots (lambda (it) (if (eq? it 'a) in-a '()))) (hash 'a #t)))
  (check-equal? (row-keys rs) '(a a1 a2 b c))
  (items-move! roots 0 2)
  (check-equal? (rows-changes! rs) (list (items-change 'move 0 3 2)))
  (check-equal? (row-keys rs) '(b c a a1 a2))
  (check-equal? (rows-parent-index rs 4) 2)
  (items-remove! roots 2)
  (check-equal? (rows-changes! rs) (list (items-change 'remove 2 3 #f)))
  (check-equal? (length (rows-watch rs)) 1 "a folder that went is not watched")
  (check-equal? (rows-changes! rs) '()))

(test-case "an open folder that was empty is watched, and gets its chevron with its first file"
  (define in-a (mutable-items '()))
  (define rs (source-rows (tree-source '(a b) (lambda (it) (if (eq? it 'a) in-a '()))) (hash 'a #t)))
  (check-equal? (source-row-kind (rows-ref rs 0)) 'leaf)
  (items-append! in-a 'a1)
  (check-equal? (rows-changes! rs) (list (items-change 'insert 1 1 #f) (items-change 'update 0 1 #f)))
  (check-equal? (source-row-kind (rows-ref rs 0)) 'expanded)
  (items-remove! in-a 0)
  (rows-changes! rs)
  (check-equal? (source-row-kind (rows-ref rs 0)) 'leaf))

(test-case "children that don't say how they change are read again when their item changes, and only the difference is told"
  (define files '(x y z))
  (define roots (mutable-items '(a b)))
  (define rs (source-rows (tree-source roots (lambda (it) (if (eq? it 'a) files '()))) (hash 'a #t)))
  (set! files '(x new z))
  (items-touch! roots 0)
  (check-equal? (rows-changes! rs)
                (list (items-change 'update 0 2 #f) (items-change 'remove 2 1 #f) (items-change 'insert 2 1 #f)
                      (items-change 'update 3 1 #f)))
  (check-equal? (row-keys rs) '(a x new z b)))

(test-case "a view hears its data only while it is in a window, and catches up when it comes back"
  (define data (mutable-items '(a)))
  (define el (list-view #:grow 1 #:source (list-source data)))
  (define holder (column el))
  (define hl (make-headless holder #:width 200 #:height 200 #:theme light-theme))
  (headless-frame! hl)
  (set-children! holder '())
  (headless-frame! hl)
  (items-append! data 'b)
  (check-equal? (headless-frame! hl) '() "nothing is asked of a view that left")
  (set-children! holder (list el))
  (headless-frame! hl)
  (check-equal? (names el) '("a" "b")))

(test-case "a source over other data replaces what was followed"
  (define data (mutable-items '(a)))
  (define src (signal (list-source data)))
  (define el (list-view #:grow 1 #:source src))
  (define hl (shown el 200 200))
  (signal-set! src (list-source '(x y)))
  (headless-frame! hl)
  (items-append! data 'b)
  (check-equal? (headless-frame! hl) '())
  (check-equal? (names el) '("x" "y")))

;; ---- rows as elements -------------------------------------------------------------------------------

(define (texts-under el) (for/list ([k (in-list (element-children el))]) (el-property k 'text)))

(test-case "#:row: each row in view is an element the function made, kept while it is in view"
  (define made '())
  (define data (mutable-items (range 1000)))
  (define el (list-view #:row-height 20 #:grow 1 #:source (list-source data) #:selected 2
                        #:row (lambda (item selected?)
                                (set! made (cons (cons item selected?) made))
                                (text (format "~a~a" item (if selected? "!" ""))))))
  (define hl (shown el 300 100))
  (check-equal? (texts-under el) '("0" "1" "2!" "3" "4") "the five rows that show")
  (check-equal? (length made) 5 "no row out of view is made")
  (check-equal? (rect-y (element-bounds (third (element-children el)))) 44)
  (check-equal? (rect-h (element-bounds (third (element-children el)))) 20)
  ;; nothing changes: nothing is made
  (set! made '())
  (headless-frame! hl)
  (check-equal? made '())
  ;; the selection moves: the two rows it touches are made again, the others kept
  (define kept (first (element-children el)))
  (root-focus! (headless-root hl) el)
  (headless-key! hl 'down)
  (check-equal? (sort made < #:key car) '((2 . #f) (3 . #t)))
  (check-eq? (first (element-children el)) kept)
  (check-equal? (texts-under el) '("0" "1" "2" "3!" "4"))
  ;; scrolling: the rows that come into view are made, those that stay are the same elements
  (set! made '())
  (define was-4 (fifth (element-children el)))
  (list-view-scroll-to! el 8)
  (headless-frame! hl)
  (check-equal? (texts-under el) '("4" "5" "6" "7" "8"))
  (check-eq? (first (element-children el)) was-4)
  (check-equal? (sort (map car made) <) '(5 6 7 8))
  ;; the data changes: an insert makes one row; an update makes that row again
  (set! made '())
  (items-insert! data 6 'new)
  (headless-frame! hl)
  (check-equal? (texts-under el) '("4" "5" "new" "6" "7"))
  (check-equal? (map car made) '(new))
  (set! made '())
  (items-touch! data 5)
  (headless-frame! hl)
  (check-equal? (map car made) '(5) "after an update, its row is made again")
  ;; a controlled selection, set by the application
  (set! made '())
  (set-property! el 'selected 5)
  (headless-frame! hl)
  (check-equal? (texts-under el) '("4" "5!" "new" "6" "7")))

(test-case "#:row: a press on a row's plain content selects the row; a control in a row takes its own presses"
  (define pressed '()) (define activated '())
  (define (list-of row-of)
    (list-view #:row-height 30 #:grow 1 #:source (list-source '(a b c)) #:row row-of #:activate-on 'click
               #:on-activate (lambda (item) (set! activated (cons item activated)))))
  (define (go-of el i) (second (element-children (list-ref (element-children el) i))))
  (define (click-on! hl target) (define at (element-absolute-bounds target)) (headless-click! hl (+ (rect-x at) 5) (+ (rect-y at) 5)))
  ;; rows that are plain elements, made again when the selection changes
  (define plain
    (list-of (lambda (item selected?)
               (row (text (symbol->string item) #:grow 1)
                    (button (if selected? "Go!" "Go") #:action (lambda () (set! pressed (cons item pressed))))))))
  (define hl (shown plain 300 200))
  (click-on! hl (go-of plain 2))
  (check-equal? pressed '(c) "the first press of a button in a row that is not selected presses it")
  (check-false (el-property plain 'selected) "and does not select the row")
  (check-equal? activated '() "or activate it")
  (headless-click! hl 40 45)
  (check-equal? (el-property plain 'selected) 'b)
  (check-equal? activated '(b))
  (check-equal? (button-text (go-of plain 1)) "Go!")
  ;; rows that are inputs: the selection changes the row's element, which stays
  (define kept
    (list-of (lambda (item selected?)
               (inputs stack-type #:orientation 'horizontal (inputs text-type (symbol->string item) #:grow 1)
                       (inputs button-type (inputs text-type (if selected? "Go!" "Go"))
                               #:action (lambda () (set! pressed (cons item pressed))))))))
  (define hl2 (shown kept 300 200))
  (define go (go-of kept 1))
  (headless-click! hl2 40 45)
  (check-eq? (go-of kept 1) go)
  (check-equal? (button-text go) "Go!")
  ;; assistive technology: a row is named by its source; its button is a node under it, its text is not
  (define rows (fifth (accessibility-tree kept)))
  (check-equal? (map second rows) '("a" "b" "c"))
  (check-equal? (map first (fifth (first rows))) '(button))
  (check-equal? (length rows) 3 "no row's element is a node beside the rows")
  (set! pressed '())
  (define under-c (first (accessibility-node-children (third (accessibility-node-children (accessibility-root kept))))))
  ((hash-ref (accessibility-node-actions under-c) 'press) #f)
  (check-equal? pressed '(c) "the button under a row is pressed through the accessibility tree"))

(test-case "#:row: a row made again from its item keeps the focus, the caret and what is typed; what the item says wins"
  (struct job (id title done? size) #:transparent)
  (define data (mutable-items (list (job 1 "a" #f 'small) (job 2 "b" #f 'small))))
  (define (change! i j) (items-set! data i j))
  (define (job-row j selected?)
    (define i (sub1 (job-id j)))
    (row (checkbox (job-title j) #:checked? (job-done? j) #:on-change (lambda (on?) (change! i (struct-copy job j [done? on?]))))
         (choice '(small medium large) #:selected (job-size j) #:on-change (lambda (n) (change! i (struct-copy job j [size n]))))
         (text-field "" #:grow 1 #:name "Note")))
  (define el (list-view #:row-height 30 #:grow 1 #:source (list-source data #:key job-id #:label job-title) #:row job-row))
  (define hl (shown el 400 200))
  (define r (headless-root hl))
  (define (at i n) (list-ref (element-children (list-ref (element-children el) i)) n))
  (define (key! . ks) (for ([k (in-list ks)]) (headless-key! hl k) (headless-frame! hl)))
  (define (update! i j) (change! i j) (headless-frame! hl))
  ;; a checkbox: Space, and Space again
  (define before (at 0 0))
  (root-focus! r before)
  (key! #\space)
  (check-true (job-done? (items-ref data 0)))
  (check-not-eq? (at 0 0) before "the row is made of new elements")
  (check-eq? (root-focused r) (at 0 0))
  (key! #\space)
  (check-false (job-done? (items-ref data 0)))
  (check-false (el-property (at 0 0) 'checked?))
  ;; the data changes what the person set
  (key! #\space)
  (update! 0 (job 1 "a" #f 'small))
  (check-false (el-property (at 0 0) 'checked?) "ticked by the person, unticked by the data")
  (root-focus! r (at 0 1))
  (key! 'down)
  (check-equal? (job-size (items-ref data 0)) 'medium)
  (check-eq? (root-focused r) (at 0 1))
  (update! 0 (job 1 "a" #f 'large))
  (check-equal? (choice-selected (at 0 1)) 'large "a control's own signal too")
  ;; what is typed and in no data, with the caret where it was
  (root-focus! r (at 0 2))
  (key! #\x #\z 'left)
  (update! 0 (job 1 "renamed" #f 'large))
  (check-eq? (root-focused r) (at 0 2))
  (key! #\y)
  (check-equal? (text-field-text (at 0 2)) "xyz")
  (check-equal? (text-field-text (at 1 2)) "" "and no other row's"))

(test-case "#:row: the focus comes to the list when a row's new element has nothing in its place"
  (define data (mutable-items '((1 . #t))))
  (define el (list-view #:row-height 30 #:grow 1 #:source (list-source data #:key car)
                        #:row (lambda (item selected?) (row (if (cdr item) (button "Go") (text "Gone"))))))
  (define hl (shown el 200 100))
  (root-focus! (headless-root hl) (first (element-children (first (element-children el)))))
  (items-set! data 0 '(1 . #f))
  (headless-frame! hl)
  (check-eq? (root-focused (headless-root hl)) el))

(test-case "#:row: another function makes the rows again; an update asks only for its rows"
  (define made '())
  (define data (mutable-items '(a b c d)))
  (define f (signal (lambda (item selected?) (set! made (cons item made)) (text (format "1 ~a" item)))))
  (define el (list-view #:row-height 20 #:grow 1 #:source (list-source data) #:row f))
  (define hl (shown el 200 200))
  (set! made '())
  (items-touch! data 1)
  (items-insert! data 0 'z)
  (headless-frame! hl)
  (check-equal? (sort made symbol<?) '(b z) "the item that changed, where it is now, and the new one")
  (signal-set! f (lambda (item selected?) (text (format "2 ~a" item))))
  (headless-frame! hl)
  (check-equal? (texts-under el) '("2 z" "2 a" "2 b" "2 c" "2 d")))

(test-case "#:row: the focus in a row that scrolls out of view comes to the list"
  (define el (list-view #:row-height 30 #:grow 1 #:source (list-source (range 100))
                        #:row (lambda (item selected?) (button (number->string item)))))
  (define hl (shown el 200 120))
  (define b (first (element-children el)))
  (root-focus! (headless-root hl) b)
  (headless-frame! hl)
  (check-eq? (root-focused (headless-root hl)) b)
  (list-view-scroll-to! el 50)
  (headless-frame! hl)
  (check-eq? (root-focused (headless-root hl)) el))

(test-case "#:row: a tree's rows start after the chevron, deeper rows further in"
  (define src (tree-source '(a) (lambda (it) (if (eq? it 'a) '(a1) '())) #:leaf? (lambda (it) (eq? it 'a1))))
  (define el (list-view #:grow 1 #:source src #:expanded (hash 'a #t) #:row (lambda (item selected?) (text (symbol->string item)))))
  (define hl (shown el 300 200))
  (define xs (for/list ([k (in-list (element-children el))]) (rect-x (element-bounds k))))
  (check-true (< (first xs) (second xs)))
  (check-equal? (- (second xs) (first xs)) 16))

(test-case "#:row: without it again, the list draws its rows itself and has no children"
  (define f (signal (lambda (item selected?) (text "x"))))
  (define el (list-view #:grow 1 #:source (list-source '(a b)) #:row f))
  (define hl (shown el 200 200))
  (check-equal? (length (element-children el)) 2)
  (signal-set! f #f)
  (headless-frame! hl)
  (check-equal? (element-children el) '()))

(test-case "#:row: a function that gives no element, and a menu, are refused with the reason"
  (define told '())
  (parameterize ([current-invoker (lambda (thunk default _) (with-handlers ([exn:fail? (lambda (e) (set! told (cons (exn-message e) told)) default)]) (thunk)))])
    (shown (list-view #:grow 1 #:source (list-source '(a)) #:row (lambda (item selected?) "a")) 200 200))
  (check-equal? (length told) 1)
  (check-regexp-match #rx"did not give an element or inputs" (car told))
  (check-exn #rx"no menu"
             (lambda () (shown (list-view #:role 'menu #:source (list-source '(a)) #:row (lambda (item selected?) (text "a"))) 200 200)))
  (check-exn #rx"#:columns"
             (lambda () (shown (list-view #:grow 1 #:columns '(("A" #f)) #:source (list-source '(a)) #:row (lambda (item selected?) (text "a"))) 200 200))))

;; ---- properties ---------------------------------------------------------------------------------------

;; A change, as numbers that are fitted to the list's length when it is made.
(define gen:op (gen:tuple (gen:one-of '(insert remove move set touch reset)) gen:natural gen:natural (gen:integer-in 0 3)))
(define fresh (let ([n 1000]) (lambda () (set! n (add1 n)) n)))
(define (apply-op! m op)
  (define len (items-count m))
  (define kind (first op)) (define a (second op)) (define b (third op)) (define n (fourth op))
  (case kind
    [(insert) (apply items-insert! m (modulo a (add1 len)) (for/list ([_ (in-range n)]) (fresh)))]
    [(remove) (let ([at (modulo a (add1 len))]) (items-remove! m at (min n (- len at))))]
    [(move) (let* ([at (modulo a (add1 len))] [n (min n (- len at))])
              (items-move! m at (modulo b (add1 (- len n))) n))]
    [(set) (when (positive? len) (items-set! m (modulo a len) (fresh)))]
    [(touch) (let ([at (modulo a (add1 len))]) (items-touch! m at (min n (- len at))))]
    [(reset) (when (zero? (modulo a 7)) (items-reset! m (for/list ([_ (in-range (modulo b 30))]) (fresh))))]))

(test-case "property: a list's rows after any run of changes are the rows made from scratch"
  (check-property
   (make-config #:tests 150)
   (property* ([start (gen:integer-in 0 40)] [ops (gen:list gen:op #:max-length 25)] [pick gen:natural] [scroll gen:natural]
              [frame-every (gen:integer-in 1 4)])
     (define data (mutable-items (range start)))
     (define src (list-source data))
     (define el (list-view #:row-height 20 #:grow 1 #:source src #:selected (and (positive? start) (modulo pick start))))
     (define hl (shown el 200 100))
     (when (positive? start) (list-view-scroll-to! el (modulo scroll start)))
     (headless-frame! hl)
     (for ([op (in-list ops)] [i (in-naturals)])
       (apply-op! data op)
       (when (zero? (modulo i frame-every)) (headless-frame! hl)))
     (headless-frame! hl)
     (define now (list-view-rows el))
     (define scratch (source-rows (list-source (items->list data)) (hash)))
     (check-equal? (row-keys now) (row-keys scratch))
     (define n (rows-count now))
     (check-true (<= 0 (list-view-top el) (max 0 (- n (list-view-visible-rows el)))) "the list is scrolled to rows it has")
     ;; what assistive technology is told is what a new view of the same data would tell
     (define again (list-view #:row-height 20 #:grow 1 #:source (list-source (items->list data)) #:selected (el-property el 'selected)))
     (define hl2 (shown again 200 100))
     (when (positive? n)
       (list-view-scroll-to! again (source-row-key (rows-ref scratch (min (sub1 n) (+ (list-view-top el) (sub1 (length (fifth (accessibility-tree el))))))))))
     (headless-frame! hl2)
     (check-equal? (list-view-top again) (list-view-top el))
     (check-equal? (accessibility-tree el) (accessibility-tree again)))))

(test-case "property: with #:row, the list's children are the rows in view, in order, after any run of changes"
  (check-property
   (make-config #:tests 100)
   (property* ([start (gen:integer-in 0 40)] [ops (gen:list gen:op #:max-length 20)] [scrolls (gen:list gen:natural #:max-length 20)])
     (define data (mutable-items (range start)))
     (define el (list-view #:row-height 20 #:grow 1 #:source (list-source data)
                           #:row (lambda (item selected?) (text (format "~a" item)))))
     (define hl (shown el 200 100))
     (for ([op (in-list ops)] [i (in-naturals)])
       (apply-op! data op)
       (define n (items-count data))
       (when (and (positive? n) (< i (length scrolls))) (list-view-scroll-to! el (items-ref data (modulo (list-ref scrolls i) n))))
       (headless-frame! hl)
       (define top (list-view-top el))
       (define shown (length (fifth (accessibility-tree el))))
       (check-equal? (length (element-children el)) shown)
       (check-equal? (texts-under el)
                     (for/list ([j (in-range top (min n (+ top shown)))])
                       (format "~a" (items-ref data j))))))))

(test-case "property: a tree's rows after any run of changes are the rows made from scratch"
  (check-property
   (make-config #:tests 100)
   (property* ([ops (gen:list (gen:tuple gen:natural gen:op) #:max-length 20)] [open (gen:list gen:boolean #:max-length 3)])
     ;; three lists that change: the roots, and the children of the roots 'a and 'b, when they are there
     (define roots (mutable-items '(a b c)))
     (define kids (hasheq 'a (mutable-items '(a1 a2)) 'b (mutable-items '())))
     (define (children it) (hash-ref kids it '()))
     (define src (tree-source roots children #:leaf? (lambda (it) (not (hash-has-key? kids it)))))
     (define expanded (for/hash ([k '(a b)] [o? (in-list open)] #:when o?) (values k #t)))
     (define el (list-view #:grow 1 #:source src #:expanded expanded))
     (define hl (shown el 200 400))
     (for ([o (in-list ops)])
       (apply-op! (list-ref (list roots (hash-ref kids 'a) (hash-ref kids 'b)) (modulo (first o) 3)) (second o))
       (headless-frame! hl))
     (define frozen (tree-source (items->list roots) (lambda (it) (items->list (children it)))
                                 #:leaf? (lambda (it) (not (hash-has-key? kids it)))))
     (check-equal? (row-keys (list-view-rows el)) (row-keys (source-rows frozen expanded))))))

(test-case "property: rows that go from one set of open branches to another are the rows made for that, and are found by their keys"
  (check-property
   (make-config #:tests 200)
   (property* ([steps (gen:list (gen:tuple (gen:list (gen:one-of '(a b c d)) #:max-length 4) gen:natural gen:op) #:max-length 8)])
     (define kids (hasheq 'a (mutable-items '(a1 b a2)) 'b (mutable-items '(b1 c)) 'c (mutable-items '(c1)) 'd (mutable-items '())))
     (define roots (mutable-items '(r1 a d r2)))
     (define src (tree-source roots (lambda (it) (hash-ref kids it '()))))
     ;; a closed branch is not watched, so whether it has children is as of when it was last read
     (define (kind r) (if (eq? (source-row-kind r) 'collapsed) 'leaf (source-row-kind r)))
     (define (all rs) (for/list ([i (in-range (rows-count rs))]) (define r (rows-ref rs i)) (list (source-row-key r) (source-row-depth r) (kind r) (rows-parent-index rs i))))
     (for/fold ([rs (source-rows src (hash))]) ([s (in-list steps)])
       (apply-op! (list-ref (list roots (hash-ref kids 'a) (hash-ref kids 'b) (hash-ref kids 'c)) (modulo (second s) 4)) (third s))
       (rows-index rs 'nobody)               ; so that there are codes to keep
       (define open (for/hash ([k (in-list (first s))]) (values k #t)))
       (define scratch (source-rows src open))
       (define now (if (rows-open! rs open) rs scratch))
       (check-equal? (all now) (all scratch))
       (for ([i (in-range (rows-count scratch))])
         (define key (source-row-key (rows-ref scratch i)))
         (check-equal? (source-row-key (rows-ref now (rows-index now key))) key))
       now))))

(test-case "property: what a tree tells takes its rows as they were to its rows as they are"
  (check-property
   (make-config #:tests 200)
   (property* ([runs (gen:list (gen:list (gen:tuple gen:natural gen:op) #:max-length 6) #:max-length 6)])
     ;; a is in the roots, b in a and c in b, each open and each with items that change
     (define kids (hasheq 'a (mutable-items '(a1 b a2)) 'b (mutable-items '(b1 c)) 'c (mutable-items '(c1))))
     (define roots (mutable-items '(r1 a r2)))
     (define expanded (hash 'a #t 'b #t 'c #t))
     (define src (tree-source roots (lambda (it) (hash-ref kids it '()))))
     (define rs (source-rows src expanded))
     (define (all rs) (for/list ([i (in-range (rows-count rs))]) (rows-ref rs i)))
     (define (parents rs) (for/list ([i (in-range (rows-count rs))]) (rows-parent-index rs i)))
     (for/fold ([before (all rs)]) ([ops (in-list runs)])
       (for ([o (in-list ops)])
         (apply-op! (list-ref (list roots (hash-ref kids 'a) (hash-ref kids 'b) (hash-ref kids 'c)) (modulo (first o) 4)) (second o)))
       (define changes (rows-changes! rs))
       (define scratch (source-rows src expanded))
       (cond
         [(eq? changes 'reset) (set! rs scratch)]
         [else
          (check-equal? (all rs) (all scratch))
          (check-equal? (parents rs) (parents scratch))
          ;; a row that no change names is the row that was there
          (define followed
            (for/fold ([rows before]) ([c (in-list changes)])
              (define at (items-change-at c)) (define n (items-change-count c))
              (case (items-change-kind c)
                [(insert) (append (take rows at) (make-list n #f) (drop rows at))]
                [(remove) (append (take rows at) (drop rows (+ at n)))]
                [(update) (append (take rows at) (make-list n #f) (drop rows (+ at n)))]
                [else
                 (define without (append (take rows at) (drop rows (+ at n))))
                 (append (take without (items-change-to c)) (take (drop rows at) n) (drop without (items-change-to c)))])))
          (check-equal? (length followed) (rows-count rs))
          (for ([was (in-list followed)] [is (in-list (all rs))] #:when was) (check-equal? was is))])
       (all rs)))))

(test-case "items move after others were taken out of a long list (#680)"
  ;; with Racket's treelist the items moved could not be read
  (define r (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator r]) (random-seed 3))
  (for ([k 60])
    (define n (+ 1100 (random 2000 r)))
    (define m (mutable-items (for/list ([i n]) i)))
    (define at (random (- n 60) r))
    (items-remove! m at 40)
    (define left (for/list ([i n] #:unless (<= at i (+ at 39))) i))
    (define from (random (- n 45) r)) (define to (random (- n 45) r))
    (items-move! m from to 3)
    (define moved (take (drop left from) 3))
    (define others (append (take left from) (drop left (+ from 3))))
    (check-equal? (for/list ([i (items-count m)]) (items-ref m i)) (append (take others to) moved (drop others to)))))
