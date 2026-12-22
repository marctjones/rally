#lang racket/base
;; Items made from other items (rally #255): filter, sort and map follow their source and tell their own changes.
(require rackunit (rename-in rackcheck [property property*]) racket/list
         "../items.rkt" "../signal.rkt" "../item-source.rkt" "../layout.rkt" "../accessibility.rkt"
         "../elements/list-view.rkt" "../theme/default.rkt" "../host/headless.rkt")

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

(test-case "sort: equal keys stay as they came; another order sorts again"
  (define data (mutable-items '((b . 1) (a . 1) (c . 0))))
  (define less (signal <))
  (define sorted (items-sort less data #:key cdr))
  (check-equal? (map car (items->list sorted)) '(c b a))
  (items-append! data '(d . 1))
  (check-equal? (map car (items->list sorted)) '(c b a d))
  (define r (rev sorted))
  (signal-set! less >)
  (check-equal? (map car (items->list sorted)) '(b a d c))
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

(define (check-follows make scratch #:ordered? [ordered? #t])
  (check-property
   (make-config #:tests 200)
   (property* ([start (gen:integer-in 0 30)] [batches (gen:list (gen:list gen:op #:max-length 4) #:max-length 12)])
     (define next 1000)
     (define (fresh) (set! next (+ next (if (even? (quotient next 3)) 1 2))) (modulo (* next 7919) 1000))
     (define data (mutable-items (for/list ([_ (in-range start)]) (fresh))))
     (define shown (make data))
     (define mirror (items->list shown))
     (for ([batch (in-list batches)])
       (define before (signal-peek (items-revision shown)))
       (for ([op (in-list batch)]) (apply-op! data op fresh))
       (define now (items->list shown))
       (check-equal? (if ordered? now (sort now <)) (scratch (items->list data)))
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
