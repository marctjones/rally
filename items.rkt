#lang racket/base
;; Items (layer 2; docs/DESIGN.md §8; rally #137): the data protocol under a list, a tree and a grid. Items
;; are counted and read by position; what they look like is somebody else's business (item-source.rkt).
;;
;;   gen:items                         the protocol. A vector, a treelist and a list follow it as they are
;;   (items-count xs)                  how many there are now
;;   (items-ref xs i)                  the one at i
;;   (items-revision xs)               #f for items that never change; else a signal of a number that goes up
;;                                     with each change, so a view that reads it follows the changes
;;   (items-changes-since xs rev)      what happened since the revision rev, oldest first, as items-change
;;                                     values; '() when nothing did; #f for "too much to tell: read it all again"
;;   (items->list xs)
;;
;;   (items-change kind at count to)   'insert: count items are now at at. 'remove: count items that were at
;;                                     at are gone. 'update: the count items at at have changed. 'move: count
;;                                     items that were at at are now at to (a position in the list without them)
;;
;; Only items-count and items-ref are required of an implementation; the others fall back to "never changes".
;; One that gives items-revision alone is read again after each change. More methods may be added the same
;; way (a count not yet known, cancelling: rally #153).
;;
;; What an implementation promises: what items-count and items-ref answer changes only together with the
;; revision, on the interface thread (signal-post! from another), and the changes it tells take the items as
;; they were at the revision asked about to the items as they are, in order.
;;
;; A list that changes:
;;   (mutable-items [seq])             holding seq's items: a list, a vector or a treelist
;;   (items-insert! m i item ...)      (items-append! m item ...)
;;   (items-remove! m i [count 1])     (items-move! m from to [count 1])
;;   (items-set! m i item)             the item at i is now item ('update)
;;   (items-touch! m i [count 1])      the items there changed inside ('update)
;;   (items-reset! m seq)              all new
;;   (mutable-items-treelist m)        what it holds now, an immutable treelist
;; Each is one change. They belong to the interface thread, as signals do; another thread hands the change
;; over (the host's call-soon, or a task's result).
(require racket/generic racket/treelist racket/list racket/contract/base "signal.rkt")
(provide gen:items
         (contract-out
          [items? (-> any/c boolean?)]
          [items-count (-> items? exact-nonnegative-integer?)]
          [items-ref (-> items? exact-nonnegative-integer? any/c)]
          [items-revision (-> items? (or/c #f signal?))]
          [items-changes-since (-> items? exact-nonnegative-integer? (or/c #f (listof items-change?)))]
          [items->list (-> items? list?)]
          [struct items-change ([kind (or/c 'insert 'remove 'update 'move)] [at exact-nonnegative-integer?]
                                [count exact-nonnegative-integer?] [to (or/c #f exact-nonnegative-integer?)])]
          [mutable-items (->* () (seq/c) mutable-items?)]
          [mutable-items? (-> any/c boolean?)]
          [mutable-items-treelist (-> mutable-items? treelist?)]
          [items-insert! (->* (mutable-items? exact-nonnegative-integer?) #:rest list? void?)]
          [items-append! (->* (mutable-items?) #:rest list? void?)]
          [items-remove! (->* (mutable-items? exact-nonnegative-integer?) (exact-nonnegative-integer?) void?)]
          [items-move! (->* (mutable-items? exact-nonnegative-integer? exact-nonnegative-integer?)
                            (exact-nonnegative-integer?) void?)]
          [items-set! (-> mutable-items? exact-nonnegative-integer? any/c void?)]
          [items-touch! (->* (mutable-items? exact-nonnegative-integer?) (exact-nonnegative-integer?) void?)]
          [items-reset! (-> mutable-items? seq/c void?)]))

(define seq/c (or/c list? vector? treelist?))
(struct items-change (kind at count to) #:transparent)

(define-generics items
  (items-count items)
  (items-ref items i)
  (items-revision items)
  (items-changes-since items rev)
  #:fast-defaults ([vector? (define (items-count v) (vector-length v))
                            (define (items-ref v i) (vector-ref v i))]
                   [treelist? (define (items-count t) (treelist-length t))
                              (define (items-ref t i) (treelist-ref t i))])
  ;; a list is read by walking it: fine for a few, and item-source.rkt copies a long one once
  #:defaults ([list? (define (items-count l) (length l))
                     (define (items-ref l i) (list-ref l i))])
  #:fallbacks [(define/generic revision-of items-revision)
               (define (items-revision xs) #f)
               ;; with a revision and no account of the changes, all that can be said is: read it again
               (define (items-changes-since xs rev)
                 (define revision (revision-of xs))
                 (if (and revision (> (signal-peek revision) rev)) #f '()))])

(define (items->list xs)
  (cond [(list? xs) xs]
        [(vector? xs) (vector->list xs)]
        [(treelist? xs) (treelist->list xs)]
        [else (for/list ([i (in-range (items-count xs))]) (items-ref xs i))]))

;; ---- a list that changes ---------------------------------------------------------------------------------
;; held: an immutable treelist, so a change costs the logarithm of the length and a reader that kept the old
;; one still has it. log: (cons revision change), newest first, the last log-length of them; floor: the
;; revision before which nothing can be told any more.

(define log-length 256)
(struct mutable-items* ([held #:mutable] revision [log #:mutable] [floor #:mutable])
  #:methods gen:items
  [(define (items-count m) (treelist-length (mutable-items*-held m)))
   (define (items-ref m i) (treelist-ref (mutable-items*-held m) i))
   (define (items-revision m) (mutable-items*-revision m))
   (define (items-changes-since m rev)
     (cond [(>= rev (signal-peek (mutable-items*-revision m))) '()]
           [(< rev (mutable-items*-floor m)) #f]
           [else (for/fold ([acc '()]) ([e (in-list (mutable-items*-log m))] #:break (<= (car e) rev))
                   (cons (cdr e) acc))]))])
(define mutable-items? mutable-items*?)
(define (mutable-items-treelist m) (mutable-items*-held m))

(define (as-treelist seq)
  (cond [(treelist? seq) seq] [(vector? seq) (vector->treelist seq)] [else (list->treelist seq)]))
(define (mutable-items [seq '()]) (mutable-items* (as-treelist seq) (signal 0) '() 0))

;; One change: the new treelist, what to tell of it (#f: nothing can be told), and the revision goes up.
(define (changed! m held change)
  (define rev (add1 (signal-peek (mutable-items*-revision m))))
  (set-mutable-items*-held! m held)
  (cond
    [change
     (define log (cons (cons rev change) (mutable-items*-log m)))
     (cond [(> (length log) log-length)
            (set-mutable-items*-log! m (take log log-length))
            (set-mutable-items*-floor! m (sub1 (car (last (mutable-items*-log m)))))]
           [else (set-mutable-items*-log! m log)])]
    [else (set-mutable-items*-log! m '()) (set-mutable-items*-floor! m rev)])
  (signal-set! (mutable-items*-revision m) rev)
  (void))

(define (check-range who m i n)
  (define len (treelist-length (mutable-items*-held m)))
  (unless (<= (+ i n) len)
    (raise-arguments-error who "the range is past the end" "at" i "count" n "length" len)))

(define (items-insert! m i . new)
  (check-range 'items-insert! m i 0)
  (unless (null? new)
    (define held (mutable-items*-held m))
    (changed! m (treelist-append (treelist-take held i) (list->treelist new) (treelist-drop held i))
              (items-change 'insert i (length new) #f))))
(define (items-append! m . new) (apply items-insert! m (treelist-length (mutable-items*-held m)) new))
(define (items-remove! m i [n 1])
  (check-range 'items-remove! m i n)
  (unless (zero? n)
    (define held (mutable-items*-held m))
    (changed! m (treelist-append (treelist-take held i) (treelist-drop held (+ i n))) (items-change 'remove i n #f))))
(define (items-move! m from to [n 1])
  (check-range 'items-move! m from n)
  (define held (mutable-items*-held m))
  (define moved (treelist-sublist held from (+ from n)))
  (define without (treelist-append (treelist-take held from) (treelist-drop held (+ from n))))
  (unless (<= to (treelist-length without))
    (raise-arguments-error 'items-move! "the place to move to is past the end" "to" to "length without them" (treelist-length without)))
  (unless (or (zero? n) (= from to))
    (changed! m (treelist-append (treelist-take without to) moved (treelist-drop without to))
              (items-change 'move from n to))))
(define (items-set! m i item)
  (check-range 'items-set! m i 1)
  (changed! m (treelist-set (mutable-items*-held m) i item) (items-change 'update i 1 #f)))
(define (items-touch! m i [n 1])
  (check-range 'items-touch! m i n)
  (unless (zero? n) (changed! m (mutable-items*-held m) (items-change 'update i n #f))))
(define (items-reset! m seq) (changed! m (as-treelist seq) #f))

(module+ test
  (require rackunit)
  (test-case "vectors, treelists and lists are items as they are"
    (for ([xs (list (vector 'a 'b 'c) (treelist 'a 'b 'c) (list 'a 'b 'c))])
      (check-true (items? xs))
      (check-equal? (items-count xs) 3)
      (check-equal? (items-ref xs 1) 'b)
      (check-false (items-revision xs))
      (check-equal? (items-changes-since xs 0) '())
      (check-equal? (items->list xs) '(a b c)))
    (check-false (items? "abc")))
  (test-case "a list that changes tells each change, in order, and counts them"
    (define m (mutable-items '(a b c)))
    (define rev (items-revision m))
    (check-equal? (signal-peek rev) 0)
    (items-insert! m 1 'x 'y)
    (items-append! m 'z)
    (items-remove! m 0)
    (items-move! m 0 3)
    (items-set! m 0 'Y)
    (items-touch! m 1 2)
    (check-equal? (items->list m) '(Y b c x z))
    (check-equal? (signal-peek rev) 6)
    (check-equal? (items-changes-since m 0)
                  (list (items-change 'insert 1 2 #f) (items-change 'insert 5 1 #f) (items-change 'remove 0 1 #f)
                        (items-change 'move 0 1 3) (items-change 'update 0 1 #f) (items-change 'update 1 2 #f)))
    (check-equal? (items-changes-since m 4) (list (items-change 'update 0 1 #f) (items-change 'update 1 2 #f)))
    (check-equal? (items-changes-since m 6) '())
    (items-reset! m (vector 1 2))
    (check-false (items-changes-since m 6) "after a reset there is nothing to tell but: read it again")
    (check-equal? (items-changes-since m 7) '())
    (items-append! m 3)
    (check-equal? (items-changes-since m 7) (list (items-change 'insert 2 1 #f)))
    (check-false (items-changes-since m 2)))
  (test-case "what changes nothing is no change; a range past the end is refused"
    (define m (mutable-items (vector 1 2 3)))
    (items-insert! m 1) (items-remove! m 1 0) (items-move! m 1 1) (items-touch! m 0 0)
    (check-equal? (signal-peek (items-revision m)) 0)
    (check-exn exn:fail:contract? (lambda () (items-remove! m 2 2)))
    (check-exn exn:fail:contract? (lambda () (items-insert! m 4 'x)))
    (check-exn exn:fail:contract? (lambda () (items-move! m 0 3)))
    (check-exn exn:fail:contract? (lambda () (items-set! m 3 'x))))
  (test-case "only the last changes are kept: older ones are 'read it again'"
    (define m (mutable-items))
    (for ([i (in-range 300)]) (items-append! m i))
    (check-false (items-changes-since m 10))
    (check-equal? (length (items-changes-since m 100)) 200)
    (check-equal? (items-count m) 300))
  (test-case "a struct that says only that it changed is read again"
    (struct counter (rev) #:methods gen:items
      [(define (items-count c) (signal-peek (counter-rev c))) (define (items-ref c i) i)
       (define (items-revision c) (counter-rev c))])
    (define c (counter (signal 2)))
    (check-equal? (items-changes-since c 2) '())
    (signal-set! (counter-rev c) 3)
    (check-false (items-changes-since c 2)))
  (test-case "a struct of one's own follows the protocol with two methods"
    (struct squares (n) #:methods gen:items
      [(define (items-count s) (squares-n s)) (define (items-ref s i) (* i i))])
    (define s (squares 5))
    (check-equal? (items->list s) '(0 1 4 9 16))
    (check-false (items-revision s))))
