#lang racket/base
;; Items made from other items (rally #255): filter, sort and map follow their source and tell their own changes.
(require rackunit "pixels.rkt" (rename-in rackcheck [property property*]) racket/list
         "../rally/private/mechanisms/items.rkt" "../rally/private/tree/signal.rkt" "../rally/private/mechanisms/item-source.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/mechanisms/accessibility.rkt"
         "../rally/private/elements/list-view.rkt" "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt" racket/class)

(define (rev xs) (signal-peek (items-revision xs)))
(define (told xs since) (items-changes-since xs since))

(test-case "filter: an insert it drops is no change; an update can bring an item in or take it out"
  (define data (mutable-items '(1 2 3 4 5 6)))
  (define evens (items-filter even? data))
  (check-equal? (items->list evens) '(2 4 6))
  (define r0 (rev evens))
  (items-insert! data 0 7 9)
  (check-equal? (rev evens) r0 "nothing an observer of the evens need hear")
  (check-equal? (told evens r0) '())
  (items-insert! data 3 8)                ; 7 9 1 8 2 3 4 5 6
  (check-equal? (told evens r0) (list (items-change 'insert 0 1 #f)))
  (check-equal? (items->list evens) '(8 2 4 6))
  (define r1 (rev evens))
  (items-set! data 4 11)                  ; the 2 becomes 11
  (items-set! data 0 10)                  ; the 7 becomes 10
  (items-set! data 6 40)                  ; the 4 becomes 40
  (check-equal? (told evens r1)
                (list (items-change 'remove 1 1 #f) (items-change 'insert 0 1 #f) (items-change 'update 2 1 #f)))
  (check-equal? (items->list evens) '(10 8 40 6))
  (define r2 (rev evens))
  (items-move! data 8 0)                  ; the 6 goes first
  (check-equal? (told evens r2) (list (items-change 'move 3 1 0)))
  (items-remove! data 0 2)
  (check-equal? (items->list evens) '(8 40))
  (items-reset! data '(2 3))
  (check-false (told evens r2))
  (check-equal? (items->list evens) '(2)))

(test-case "filter: another keep? tells what left and what came, and nothing when the answer is the same"
  (define data (mutable-items (range 10)))
  (define keep? (signal even?))
  (define shown (items-filter keep? data))
  (check-equal? (items->list shown) '(0 2 4 6 8))
  (define r0 (rev shown))
  (signal-set! keep? (lambda (n) (and (even? n) (> n 3))))
  (check-equal? (told shown r0) (list (items-change 'remove 0 2 #f)))
  (define r1 (rev shown))
  (signal-set! keep? (lambda (n) (> n 3)))
  (check-equal? (items->list shown) '(4 5 6 7 8 9))
  (check-equal? (told shown r1) (list (items-change 'insert 1 1 #f) (items-change 'insert 3 1 #f) (items-change 'insert 5 1 #f)))
  (define r2 (rev shown))
  (signal-set! keep? (lambda (n) (> n 3.5)))
  (check-equal? (rev shown) r2))

(test-case "sort: an insert goes to its place, a changed key is a move, a move in the source is nothing"
  (define data (mutable-items '("pear" "apple" "fig")))
  (define sorted (items-sort string<? data))
  (check-equal? (items->list sorted) '("apple" "fig" "pear"))
  (define r0 (rev sorted))
  (items-append! data "kiwi")
  (check-equal? (told sorted r0) (list (items-change 'insert 2 1 #f)))
  (define r1 (rev sorted))
  (items-move! data 0 3)
  (check-equal? (rev sorted) r1)
  (items-set! data 0 "zucchini")          ; apple, now first in the source
  (check-equal? (items->list sorted) '("fig" "kiwi" "pear" "zucchini"))
  (check-equal? (told sorted r1) (list (items-change 'move 0 1 3) (items-change 'update 3 1 #f)))
  (define r2 (rev sorted))
  (items-touch! data 1)
  (check-equal? (told sorted r2) (list (items-change 'update 0 1 #f)))
  (items-remove! data 1 2)
  (check-equal? (items->list sorted) '("pear" "zucchini")))

(test-case "sort: equal keys are in the source's order, however the order was reached"
  (define data (mutable-items '((a . 1) (b . 1) (c . 1) (z . 0))))
  (define sorted (items-sort < data #:key cdr))
  (define (names) (map car (items->list sorted)))
  (check-equal? (names) '(z a b c))
  (define r (rev sorted))
  (items-move! data 0 2)                  ; b c a z
  (check-equal? (names) '(z b c a))
  (check-equal? (told sorted r) (list (items-change 'move 1 1 3)))
  (items-insert! data 1 '(n . 1))         ; b n c a z
  (check-equal? (names) '(z b n c a))
  (items-set! data 4 '(z . 1))
  (check-equal? (names) '(b n c a z)))

(test-case "a keep? that raises part of the way leaves nothing half done"
  (define data (mutable-items (range 10)))
  (define bad? #f)
  (define shown (items-filter (lambda (n) (when (and bad? (= n 12)) (raise 'refused)) (even? n)) data))
  (check-equal? (items-count shown) 5)
  (define r (rev shown))
  (set! bad? #t)
  (items-insert! data 0 20 12 22)
  (check-exn (lambda (e) (eq? e 'refused)) (lambda () (items-count shown)))
  (set! bad? #f)
  (check-equal? (items->list shown) '(20 12 22 0 2 4 6 8))
  (check-false (told shown r) "whoever held the old revision reads it all again"))

(test-case "a change of many items is not followed one at a time"
  (define keys 0) (define compared 0)
  (define data (mutable-items (build-vector 20000 values)))
  (define sorted (items-sort (lambda (a b) (set! compared (add1 compared)) (< a b)) data #:key (lambda (n) (set! keys (add1 keys)) n)))
  (check-equal? (items-count sorted) 20000)
  (define r (rev sorted))
  (set! keys 0) (set! compared 0)
  (apply items-insert! data 0 (range -3000 0))
  (check-equal? (items-ref sorted 0) -3000)
  (check-false (told sorted r))
  (check-equal? keys 23000 "one new sort")
  (check-true (< compared 700000) (format "~a comparisons; a sort of 23,000 needs some 330,000 at most" compared)))

(test-case "what is made from items is let go with whoever held it: its source does not keep it"
  (define data (mutable-items (range 100)))
  (define box (make-weak-box (let ([f (items-filter even? data)]) (items-count f) (signal-ref (items-revision f)) f)))
  (items-append! data 100)
  (collect-garbage) (collect-garbage)
  (check-false (weak-box-value box)))

(test-case "sort: another order sorts again"
  (define data (mutable-items '((b . 1) (a . 1) (c . 0))))
  (define less (signal <))
  (define sorted (items-sort less data #:key cdr))
  (check-equal? (map car (items->list sorted)) '(c b a))
  (define r (rev sorted))
  (signal-set! less >)
  (check-equal? (map car (items->list sorted)) '(b a c))
  (check-false (told sorted r)))

(test-case "map: each item through the function when it is read; the source's changes are its own"
  (define asked 0)
  (define data (mutable-items '(1 2 3)))
  (define doubled (items-map (lambda (n) (set! asked (add1 asked)) (* 2 n)) data))
  (check-equal? asked 0)
  (check-equal? (items-ref doubled 2) 6)
  (check-equal? asked 1)
  (items-insert! data 0 5)
  (check-equal? (told doubled 0) (list (items-change 'insert 0 1 #f)))
  (check-equal? (items->list doubled) '(10 2 4 6)))

(test-case "over data that never changes they never change; over a list they read by position"
  (check-false (items-revision (items-filter even? (vector 1 2 3))))
  (check-false (items-revision (items-sort < '(3 1 2))))
  (check-equal? (items->list (items-sort < '(3 1 2))) '(1 2 3))
  (check-true (signal? (items-revision (items-filter (signal even?) (vector 1 2 3))))))

(test-case "one insert into 100,000 asks keep? and the key once each, and nothing is asked until something reads"
  (define keeps 0) (define keys 0)
  (define data (mutable-items (build-vector 100000 values)))
  (define shown (items-sort < (items-filter (lambda (n) (set! keeps (add1 keeps)) (even? n)) data)
                            #:key (lambda (n) (set! keys (add1 keys)) n)))
  (check-equal? keeps 0)
  (check-equal? (items-count shown) 50000)
  (set! keeps 0) (set! keys 0)
  (items-insert! data 500 -2)
  (check-equal? keeps 0 "a change nobody reads costs nothing")
  (check-equal? (items-ref shown 0) -2)
  (check-equal? (list keeps keys) '(1 1)))

(test-case "a list over a filter follows the search and keeps its selection"
  (define data (mutable-items '("apple" "apricot" "banana" "blueberry" "cherry")))
  (define query (signal ""))
  (define keep? (signal-map (lambda (q) (lambda (s) (regexp-match? (regexp-quote q) s))) query))
  (define el (list-view #:grow 1 #:source (list-source (items-filter keep? data)) #:selected "blueberry"))
  (define hl (make-headless (column el) #:width 200 #:height 200 #:theme light-theme))
  (define (names) (map second (fifth (accessibility-tree el))))
  (define (selected) (for/list ([r (in-list (fifth (accessibility-tree el)))] #:when (memq 'selected (fourth r))) (second r)))
  (headless-frame! hl)
  (check-equal? (length (names)) 5)
  (signal-set! query "b")
  (headless-frame! hl)
  (check-equal? (names) '("banana" "blueberry"))
  (check-equal? (selected) '("blueberry"))
  (items-append! data "bilberry")
  (items-append! data "date")
  (headless-frame! hl)
  (check-equal? (names) '("banana" "blueberry" "bilberry"))
  (signal-set! query "")
  (headless-frame! hl)
  (check-equal? (length (names)) 7)
  (check-equal? (selected) '("blueberry")))

(test-case "a search over 100,000 rows is too much to tell, and the list still stays at the row it was at"
  (define data (build-vector 100000 values))
  (define keep? (signal (lambda (n) #t)))
  (define found (items-filter keep? data))
  (define el (list-view #:row-height 20 #:grow 1 #:source (list-source found) #:selected 60004))
  (define hl (make-headless (column el) #:width 200 #:height 200 #:theme light-theme))
  (define (first-name) (second (first (fifth (accessibility-tree el)))))
  (list-view-scroll-to! el 60009)
  (headless-frame! hl)
  (check-equal? (first-name) "60000")
  (define r (rev found))
  (signal-set! keep? even?)
  (headless-frame! hl)
  (check-false (told found r))
  (check-equal? (items-count found) 50000)
  (check-equal? (first-name) "60000" "the row at the top is still at the top, at another index")
  (check-equal? (list-view-top el) 30000)
  ;; the row at the top is kept no more: the list stays at its index, among the rows there are
  (signal-set! keep? (lambda (n) (< n 100)))
  (headless-frame! hl)
  (check-equal? (list-view-top el) 90)
  ;; and a list at its start stays at its start
  (signal-set! keep? odd?)
  (headless-frame! hl)
  (list-view-scroll-to! el 1)
  (headless-frame! hl)
  (signal-set! keep? (lambda (n) #t))
  (headless-frame! hl)
  (check-equal? (list-view-top el) 0))

;; ---- properties ---------------------------------------------------------------------------------------

(define gen:op (gen:tuple (gen:one-of '(insert remove move set touch reset)) gen:natural gen:natural (gen:integer-in 0 3)))
(define (apply-op! m op fresh)
  (define len (items-count m))
  (define kind (first op)) (define a (second op)) (define b (third op)) (define n (fourth op))
  (case kind
    [(insert) (apply items-insert! m (modulo a (add1 len)) (for/list ([_ (in-range n)]) (fresh)))]
    [(remove) (let ([at (modulo a (add1 len))]) (items-remove! m at (min n (- len at))))]
    [(move) (let* ([at (modulo a (add1 len))] [n (min n (- len at))])
              (items-move! m at (modulo b (add1 (- len n))) n))]
    [(set) (when (positive? len) (items-set! m (modulo a len) (fresh)))]
    [(touch) (let ([at (modulo a (add1 len))]) (items-touch! m at (min n (- len at))))]
    [(reset) (when (zero? (modulo a 9)) (items-reset! m (for/list ([_ (in-range (modulo b 20))]) (fresh))))]))

;; The old result with the told changes applied: what was put in or changed is not known from the changes, so
;; it is a hole; everything else must be where the changes say.
(define hole (string->uninterned-symbol "hole"))
(define (apply-told lst changes)
  (for/fold ([lst lst]) ([c (in-list changes)])
    (define at (items-change-at c)) (define n (items-change-count c))
    (case (items-change-kind c)
      [(insert) (append (take lst at) (make-list n hole) (drop lst at))]
      [(remove) (append (take lst at) (drop lst (+ at n)))]
      [(update) (append (take lst at) (make-list n hole) (drop lst (+ at n)))]
      [(move) (let* ([moved (take (drop lst at) n)] [without (append (take lst at) (drop lst (+ at n)))] [to (items-change-to c)])
                (append (take without to) moved (drop without to)))])))
(define (agrees? mirror now)
  (and (= (length mirror) (length now))
       (for/and ([m (in-list mirror)] [x (in-list now)]) (or (eq? m hole) (equal? m x)))))

(define (check-follows make scratch #:retune [retune void])
  (check-property
   (make-config #:tests 200)
   (property* ([start (gen:integer-in 0 30)] [batches (gen:list (gen:list gen:op #:max-length 4) #:max-length 12)])
     (define next 1000)
     (define (fresh) (set! next (+ next (if (even? (quotient next 3)) 1 2))) (modulo (* next 7919) 12))   ; few values: many equal
     (define data (mutable-items (for/list ([_ (in-range start)]) (fresh))))
     (define shown (make data))
     (define mirror (items->list shown))
     (for ([batch (in-list batches)])
       (define before (signal-peek (items-revision shown)))
       (for ([op (in-list batch)]) (apply-op! data op fresh))
       (retune (length batch))
       (define now (items->list shown))
       (check-equal? now (scratch (items->list data)))
       (define changes (items-changes-since shown before))
       (set! mirror (if changes (apply-told mirror changes) now))
       (check-true (agrees? mirror now) (format "~a told ~a, which gives ~a, but it holds ~a" batch changes mirror now))
       (set! mirror now)))))

(test-case "property: a filter is the filter of its source, and its told changes lead from the old result to the new"
  (check-follows (lambda (data) (items-filter even? data)) (lambda (l) (filter even? l))))
(test-case "property: a sort is the sort of its source, and its told changes lead from the old result to the new"
  (check-follows (lambda (data) (items-sort < data)) (lambda (l) (sort l <))))
(test-case "property: a map, and a sort of a filter of a map"
  (check-follows (lambda (data) (items-map add1 data)) (lambda (l) (map add1 l)))
  (check-follows (lambda (data) (items-sort < (items-filter even? (items-map add1 data))))
                 (lambda (l) (sort (filter even? (map add1 l)) <))))

(test-case "property: a filter whose keep? changes, alone or with its source, and a sort whose order does"
  (define divisor (signal 2))
  (define keep? (signal-map (lambda (d) (lambda (n) (zero? (modulo n d)))) divisor))
  (check-follows (lambda (data) (items-filter keep? data))
                 (lambda (l) (filter (lambda (n) (zero? (modulo n (signal-peek divisor)))) l))
                 #:retune (lambda (n) (when (odd? n) (signal-set! divisor (+ 2 (modulo (+ n (signal-peek divisor)) 3))))))
  (define less (signal <))
  (check-follows (lambda (data) (items-sort less data))
                 (lambda (l) (sort l (signal-peek less)))
                 #:retune (lambda (n) (when (= n 3) (signal-set! less (if (eq? (signal-peek less) <) > <))))))

;; ---- sorting by a heading (rally #219) ------------------------------------------------------------------

(test-case "a click on a heading asks for a sort: the sorted column's the other way, another's ascending"
  (define sorted (signal #f))
  (define asked '())
  (define el
    (list-view #:row-height 20 #:grow 1 #:columns '(("Name" #f) ("" 20) ("Size" 60))
               #:source (list-source '("b" "a") #:cells (lambda (s) (list "" "1")))
               #:sorted sorted
               #:on-sort (lambda (column direction) (set! asked (cons (list column direction) asked))
                           (signal-set! sorted (cons column direction)))))
  (define hl (make-headless (column el) #:width 200 #:height 200 #:theme light-theme))
  (headless-click! hl 30 10)
  (headless-click! hl 30 10)
  (headless-click! hl 180 10)
  (headless-click! hl 118 10)                ; a column with no heading asks nothing (it spans 108 to 128)
  (check-equal? (reverse asked) '((0 ascending) (0 descending) (2 ascending)))
  ;; the headings are told, the sorted one with its direction, and can be pressed
  (define headings (filter (lambda (n) (eq? (first n) 'column-header)) (fifth (accessibility-tree el))))
  (check-equal? (map second headings) '("Name" "Size"))
  (check-equal? (map fourth headings) '(() (sorted-ascending)))
  ((hash-ref (accessibility-node-actions (second (accessibility-node-children (accessibility-root el)))) 'press) #f)
  (check-equal? (signal-peek sorted) '(2 . descending))
  (check-equal? (map second (filter (lambda (n) (eq? (first n) 'list-item)) (fifth (accessibility-tree el)))) '("b" "a")
                "the list sorts nothing itself"))

(test-case "without #:on-sort headings are told as headings (rally #446), and a press on one does nothing"
  (define el (list-view #:row-height 20 #:grow 1 #:columns '(("Name" #f) ("Size" 60)) #:source (list-source '("b" "a"))))
  (define hl (make-headless (column el) #:width 200 #:height 200 #:theme light-theme))
  (headless-click! hl 30 10)
  (check-equal? (map first (fifth (accessibility-tree el))) '(column-header column-header list-item list-item))
  (check-equal? (accessibility-node-action-names (car (accessibility-node-children (accessibility-root el)))) '()))

(test-case "the sorted heading has a mark, which turns with the direction"
  (define sorted (signal #f))
  (define el (list-view #:row-height 20 #:grow 1 #:columns '(("Name" #f) ("Size" 60)) #:source (list-source '("b" "a"))
                        #:sorted sorted #:on-sort void))
  (define hl (make-headless (column el) #:width 200 #:height 200 #:theme light-theme))
  (define (heading) (let ([px (make-bytes (* 4 200 20))]) (get-argb-pixels (headless-picture hl) 0 0 200 20 px) px))
  (define plain (heading))
  (signal-set! sorted '(0 . ascending)) (headless-frame! hl)
  (define up (heading))
  (signal-set! sorted '(0 . descending)) (headless-frame! hl)
  (define down (heading))
  (check-false (equal? plain up))
  (check-false (equal? up down)))

(test-case "a heading sorts a list through items-sort, and the list keeps its selection"
  (define data (mutable-items '("pear" "apple" "fig")))
  (define sorted (signal #f))
  (define order (signal-map (lambda (by) (cond [(not by) (lambda (a b) #f)] [(eq? (cdr by) 'ascending) string<?] [else string>?])) sorted))
  (define el (list-view #:row-height 20 #:grow 1 #:columns '(("Name" #f)) #:selected "pear"
                        #:source (list-source (items-sort order data))
                        #:sorted sorted #:on-sort (lambda (c d) (signal-set! sorted (cons c d)))))
  (define hl (make-headless (column el) #:width 200 #:height 200 #:theme light-theme))
  (define (rows) (filter (lambda (n) (eq? (first n) 'list-item)) (fifth (accessibility-tree el))))
  (check-equal? (map second (rows)) '("pear" "apple" "fig"))
  (headless-click! hl 30 10)
  (check-equal? (map second (rows)) '("apple" "fig" "pear"))
  (check-equal? (for/list ([r (in-list (rows))] #:when (memq 'selected (fourth r))) (second r)) '("pear"))
  (items-append! data "banana")
  (headless-frame! hl)
  (check-equal? (map second (rows)) '("apple" "banana" "fig" "pear"))
  (headless-click! hl 30 10)
  (check-equal? (map second (rows)) '("pear" "fig" "banana" "apple")))

(test-case "after a sort from the middle of a list: the selected row stays where it was on screen if it was in view, and otherwise the list stays as far down"
  (define data (build-vector 1000 values))
  (define order (signal <))
  (define (make selected)
    (define el (list-view #:row-height 20 #:grow 1 #:source (list-source (items-sort order data)) #:selected selected))
    (define hl (make-headless (column el) #:width 200 #:height 200 #:theme light-theme))
    (list-view-scroll-to! el 409)
    (headless-frame! hl)
    (values el hl))
  (define (rows el) (map second (fifth (accessibility-tree el))))
  ;; row 403 is selected and third in view
  (define-values (el hl) (make 403))
  (define top (list-view-top el))
  (check-equal? (- 403 top) 3)
  (signal-set! order >)
  (headless-frame! hl)
  (check-equal? (list-ref (rows el) 3) "403" "still the fourth row on screen")
  (signal-set! order <)
  (headless-frame! hl)
  (check-equal? (list-view-top el) top)
  ;; nothing selected in view: the list stays 400 rows down, among other rows
  (define-values (el2 hl2) (make 5))
  (define top2 (list-view-top el2))
  (signal-set! order >)
  (headless-frame! hl2)
  (check-equal? (list-view-top el2) top2)
  (check-equal? (first (rows el2)) (number->string (- 999 top2))))
