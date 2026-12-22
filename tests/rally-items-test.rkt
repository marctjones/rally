#lang racket/base
;; Items that change (rally #137): a list view follows its data's changes by what changed, so that a
;; change in a long list costs a page of rows, and the rows in view and the selection stay where they are.
(require rackunit (rename-in rackcheck [property property*]) racket/list
         "../geom.rkt" "../element.rkt" "../layout.rkt" "../root.rkt" "../items.rkt" "../item-source.rkt" "../signal.rkt"
         "../accessibility.rkt" "../elements/list-view.rkt" "../theme/default.rkt" "../host/headless.rkt")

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
  (check-equal? (property el 'selected) 50004)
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
  (check-equal? (property el 'selected) 'a "the key is the application's to change")
  (headless-key! hl 'down)
  (check-equal? (property el 'selected) 'c "with no selected row, Down starts at the top"))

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
     (define again (list-view #:row-height 20 #:grow 1 #:source (list-source (items->list data)) #:selected (property el 'selected)))
     (define hl2 (shown again 200 100))
     (when (positive? n)
       (list-view-scroll-to! again (source-row-key (rows-ref scratch (min (sub1 n) (+ (list-view-top el) (sub1 (list-view-visible-rows el))))))))
     (headless-frame! hl2)
     (check-equal? (list-view-top again) (list-view-top el))
     (check-equal? (accessibility-tree el) (accessibility-tree again)))))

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
