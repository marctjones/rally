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
;;   (items-arriving xs)               #f when what there is, is all; else a signal of whether more may come without
;;                                     anyone changing anything (arriving.rkt; rally #153)
;;   (items->list xs)
;;
;;   (items-change kind at count to)   'insert: count items are now at at. 'remove: count items that were at
;;                                     at are gone. 'update: the count items at at have changed. 'move: count
;;                                     items that were at at are now at to (a position in the list without them)
;;
;; Only items-count and items-ref are required of an implementation; the others fall back to "never changes".
;; One that gives items-revision alone is read again after each change. More methods may be added the same way.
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
;;
;; Items made from other items, which follow them (rally #255):
;;   (items-filter keep? xs)           those keep? says yes to. keep? may be a signal of a procedure
;;   (items-sort less? xs #:key key)   in the order of less? on (key item); equal ones in the source's order.
;;                                     less? may be a signal of a procedure
;;   (items-map f xs)                  (f item) for each, applied each time one is read: a list over it wants a
;;                                     #:key, since (f item) twice is two values
;; Each tells its own changes from its source's: an insert the filter drops is no change, an update that
;; changes a sort key is a move. Nothing is computed until something asks. They chain.
;;   (items-index-after i change)      where the item that was at i is after change, or #f when it is gone:
;;                                     for a view or a translator, which is told several changes at once
;; Each is one change. They belong to the interface thread, as signals do; another thread hands the change
;; over (the host's call-soon, or a task's result).
(require racket/generic racket/treelist racket/list racket/vector "../base/chunked.rkt" "../base/contract.rkt" "../tree/signal.rkt")
(provide gen:items
         (contract-out
          [items? (-> any/c boolean?)]
          [items-count (-> items? exact-nonnegative-integer?)]
          [items-ref (-> items? exact-nonnegative-integer? any/c)]
          [items-revision (-> items? (or/c #f signal?))]
          [items-changes-since (-> items? exact-nonnegative-integer? (or/c #f (listof items-change?)))]
          [items-arriving (-> items? (or/c #f signal?))]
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
          [items-reset! (-> mutable-items? seq/c void?)]
          [items-filter (-> (or/c signal? (-> any/c any/c)) items? items?)]
          [items-sort (->* ((or/c signal? (-> any/c any/c any/c)) items?) (#:key (-> any/c any/c)) items?)]
          [items-map (-> (-> any/c any/c) items? items?)]
          [items-index-after (-> exact-nonnegative-integer? items-change? (or/c #f exact-nonnegative-integer?))]))

(define seq/c (or/c list? vector? treelist?))
(struct items-change (kind at count to) #:transparent)

(define-generics items
  (items-count items)
  (items-ref items i)
  (items-revision items)
  (items-changes-since items rev)
  (items-arriving items)
  #:fast-defaults ([vector? (define (items-count v) (vector-length v))
                            (define (items-ref v i) (vector-ref v i))]
                   [treelist? (define (items-count t) (treelist-length t))
                              (define (items-ref t i) (treelist-ref t i))])
  ;; a list is read by walking it: fine for a few, and item-source.rkt copies a long one once
  #:defaults ([list? (define (items-count l) (length l))
                     (define (items-ref l i) (list-ref l i))])
  #:fallbacks [(define/generic revision-of items-revision)
               (define (items-revision xs) #f)
               (define (items-arriving xs) #f)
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
;; held: chunked (base/chunked.rkt), so a change costs little in a long list and a reader that kept the old one still has it. as-treelist: the
;; treelist of it, once asked for. log: (cons revision change), newest first, the last log-length of them; floor: the
;; revision before which nothing can be told any more.

(define log-length 256)
(struct mutable-items* ([held #:mutable] [treelist #:mutable] revision [log #:mutable] [floor #:mutable])
  #:methods gen:items
  [(define (items-count m) (chunked-count (mutable-items*-held m)))
   (define (items-ref m i) (chunked-ref (mutable-items*-held m) i))
   (define (items-revision m) (mutable-items*-revision m))
   (define (items-changes-since m rev)
     (cond [(>= rev (signal-peek (mutable-items*-revision m))) '()]
           [(< rev (mutable-items*-floor m)) #f]
           [else (for/fold ([acc '()]) ([e (in-list (mutable-items*-log m))] #:break (<= (car e) rev))
                   (cons (cdr e) acc))]))])
(define mutable-items? mutable-items*?)
(define (mutable-items-treelist m)
  (or (mutable-items*-treelist m)
      (let ([t (list->treelist (chunked->list (mutable-items*-held m)))]) (set-mutable-items*-treelist! m t) t)))

(define (as-chunked seq)
  (cond [(treelist? seq) (list->chunked (treelist->list seq))] [(vector? seq) (vector->chunked seq)] [else (list->chunked seq)]))
(define (mutable-items [seq '()]) (mutable-items* (as-chunked seq) (and (treelist? seq) seq) (signal 0) '() 0))

;; One change: what it holds now, what to tell of it (#f: nothing can be told), and the revision goes up.
(define (changed! m held change)
  (define rev (add1 (signal-peek (mutable-items*-revision m))))
  (unless (eq? held (mutable-items*-held m)) (set-mutable-items*-treelist! m #f))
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
  (define len (chunked-count (mutable-items*-held m)))
  (unless (<= (+ i n) len)
    (raise-arguments-error who "the range is past the end" "at" i "count" n "length" len)))

(define (items-insert! m i . new)
  (check-range 'items-insert! m i 0)
  (unless (null? new)
    (define held (mutable-items*-held m))
    (changed! m (chunked-splice held i 0 (list->vector new))
              (items-change 'insert i (length new) #f))))
(define (items-append! m . new) (apply items-insert! m (chunked-count (mutable-items*-held m)) new))
(define (items-remove! m i [n 1])
  (check-range 'items-remove! m i n)
  (unless (zero? n)
    (define held (mutable-items*-held m))
    (changed! m (chunked-splice held i n (vector)) (items-change 'remove i n #f))))
(define (items-move! m from to [n 1])
  (check-range 'items-move! m from n)
  (define held (mutable-items*-held m))
  (define moved (chunked-slice held from (+ from n)))
  (define without (chunked-splice held from n (vector)))
  (unless (<= to (chunked-count without))
    (raise-arguments-error 'items-move! "the place to move to is past the end" "to" to "length without them" (chunked-count without)))
  (unless (or (zero? n) (= from to))
    (changed! m (chunked-splice without to 0 moved)
              (items-change 'move from n to))))
(define (items-set! m i item)
  (check-range 'items-set! m i 1)
  (changed! m (chunked-set (mutable-items*-held m) i item) (items-change 'update i 1 #f)))
(define (items-touch! m i [n 1])
  (check-range 'items-touch! m i n)
  (unless (zero? n) (changed! m (mutable-items*-held m) (items-change 'update i n #f))))
(define (items-reset! m seq) (changed! m (as-chunked seq) #f))

;; ---- where an item went -----------------------------------------------------------------------------------

(define (items-index-after i c)
  (define at (items-change-at c)) (define n (items-change-count c))
  (case (items-change-kind c)
    [(insert) (if (>= i at) (+ i n) i)]
    [(remove) (cond [(< i at) i] [(< i (+ at n)) #f] [else (- i n)])]
    [(move)
     (define to (items-change-to c))
     (cond [(and (>= i at) (< i (+ at n))) (+ to (- i at))]
           [else (define j (if (>= i (+ at n)) (- i n) i))
                 (if (>= j to) (+ j n) j)])]
    [else i]))

;; Where the item at i, after the first of some changes, is after the rest of them.
(define (index-at-last i later) (for/fold ([i i]) ([c (in-list later)]) (and i (items-index-after i c))))

;; ---- items made from other items ----------------------------------------------------------------------------
;; One struct of closures over the state each kind keeps. A journal holds what it told: its revision and its
;; last changes, as mutable-items has.

(struct derived (count ref revision since arriving)
  #:methods gen:items
  [(define (items-count d) ((derived-count d)))
   (define (items-ref d i) ((derived-ref d) i))
   (define (items-revision d) (derived-revision d))
   (define (items-changes-since d rev) ((derived-since d) rev))
   (define (items-arriving d) (derived-arriving d))])

(struct journal ([rev #:mutable] [log #:mutable] [floor #:mutable]))
;; changes: this one's own, oldest first, or #f for "read it all again".
(define (journal-add! j changes)
  (cond
    [(not changes)
     (set-journal-rev! j (add1 (journal-rev j)))
     (set-journal-log! j '())
     (set-journal-floor! j (journal-rev j))]
    [else
     (for ([c (in-list changes)])
       (set-journal-rev! j (add1 (journal-rev j)))
       (set-journal-log! j (cons (cons (journal-rev j) c) (journal-log j))))
     (when (> (length (journal-log j)) log-length)
       (set-journal-log! j (take (journal-log j) log-length))
       (set-journal-floor! j (sub1 (car (last (journal-log j))))))]))
(define (journal-since j rev)
  (cond [(>= rev (journal-rev j)) '()]
        [(< rev (journal-floor j)) #f]
        [else (for/fold ([acc '()]) ([e (in-list (journal-log j))] #:break (<= (car e) rev)) (cons (cdr e) acc))]))

(define (value-now v) (if (signal? v) (signal-peek v) v))
(define (direct xs) (if (list? xs) (list->vector xs) xs))    ; a list is read by walking: copied once

;; What follows source and the signals among settings. build!: makes the state from the source as it is.
;; translate!: brings the state up to date with the source's changes, and gives its own (or #f).
;; retune!: the same for a change of the settings alone. count and ref read the state.
(define (following source settings #:build! build! #:translate! translate! #:retune! retune! #:count count #:ref ref)
  (define j (journal 0 '() 0))
  (define source-revision (items-revision source))
  (define signals (filter signal? settings))
  (define built? #f) (define seen-revision #f) (define seen-settings #f)
  (define (seen!)
    (set! seen-revision (and source-revision (signal-peek source-revision)))
    (set! seen-settings (map value-now settings)))
  (define (sync!)
    (cond
      [(not built?) (build!) (set! built? #t) (seen!)]
      [else
       (define retuned? (not (andmap eq? seen-settings (map value-now settings))))
       (define moved? (and source-revision (not (eqv? seen-revision (signal-peek source-revision)))))
       (when (or retuned? moved?)
         (define theirs (if moved? (items-changes-since source seen-revision) '()))
         ;; keep?, less? and key are the application's and may raise part of the way through: then the state is
         ;; neither the old nor the new, so it is made again at the next read, and readers are told to read again
         (define own
           (with-handlers ([(lambda (e) #t) (lambda (e) (set! built? #f) (journal-add! j #f) (raise e))])
             (cond [(or (not theirs) (and retuned? moved?)) (build!) #f]
                   [retuned? (retune!)]
                   [else (translate! theirs)])))
         (journal-add! j own)
         (seen!))]))
  (derived (lambda () (sync!) (count))
           (lambda (i) (sync!) (ref i))
           (and (or source-revision (pair? signals))
                (computed (lambda ()
                            (when source-revision (signal-ref source-revision))
                            (for-each signal-ref signals)
                            (sync!)
                            (journal-rev j))))
           (lambda (rev) (sync!) (journal-since j rev))
           (items-arriving source)))

;; Whether changes of these kinds touch more items than limit: past it a translator that works an item at a
;; time (each a pass over its state) makes its state again and says "read it all again".
(define (more-than? limit changes kinds)
  (> (for/sum ([c (in-list changes)]) (if (memq (items-change-kind c) kinds) (items-change-count c) 0)) limit))
(define one-by-one 64)

;; The first index in the ascending vector v whose value is not below x.
(define (lower-bound v x)
  (let loop ([lo 0] [hi (vector-length v)])
    (cond [(= lo hi) lo]
          [else (define mid (quotient (+ lo hi) 2))
                (if (< (vector-ref v mid) x) (loop (add1 mid) hi) (loop lo mid))])))
(define (vector-splice v from to new) (vector-append (vector-copy v 0 from) new (vector-copy v to)))

;; filter. kept: the source's indices of the kept items, ascending.
(define (items-filter keep? xs)
  (define source (direct xs))
  (define kept (vector))
  (define (keep?-now) (value-now keep?))
  (define (all-kept)
    (define keep (keep?-now))
    (for/vector ([i (in-range (items-count source))] #:when (keep (items-ref source i))) i))
  (define (shift! from by) (for ([p (in-range from (vector-length kept))]) (vector-set! kept p (+ (vector-ref kept p) by))))
  (define (translate! changes)
    (cond [(more-than? one-by-one changes '(update)) (set! kept (all-kept)) #f]
          [else (translate-each! changes)]))
  (define (translate-each! changes)
    (define keep (keep?-now))
    (let loop ([cs changes] [told '()])
      (cond
        [(null? cs) (reverse told)]
        [else
         (define c (car cs)) (define later (cdr cs))
         (define at (items-change-at c)) (define n (items-change-count c))
         ;; the item now at i (after c): whether it is kept, asked of it as it is at last
         (define (kept-at-last? i otherwise)
           (define last-i (index-at-last i later))
           (if last-i (and (keep (items-ref source last-i)) #t) otherwise))
         (case (items-change-kind c)
           [(insert)
            (define p (lower-bound kept at))
            (define new (for/vector ([i (in-range at (+ at n))] #:when (kept-at-last? i #f)) i))
            (shift! p n)
            (set! kept (vector-splice kept p p new))
            (loop later (if (zero? (vector-length new)) told (cons (items-change 'insert p (vector-length new) #f) told)))]
           [(remove)
            (define p (lower-bound kept at)) (define q (lower-bound kept (+ at n)))
            (shift! q (- n))
            (set! kept (vector-splice kept p q (vector)))
            (loop later (if (= p q) told (cons (items-change 'remove p (- q p) #f) told)))]
           [(move)
            (define to (items-change-to c))
            (define p (lower-bound kept at)) (define q (lower-bound kept (+ at n)))
            (define moved (for/vector ([i (in-vector kept p q)]) (+ (- i at) to)))
            (shift! q (- n))
            (set! kept (vector-splice kept p q (vector)))
            (define p* (lower-bound kept to))
            (shift! p* n)
            (set! kept (vector-splice kept p* p* moved))
            (loop later (if (or (= p q) (= p p*)) told (cons (items-change 'move p (- q p) p*) told)))]
           [else
            (loop later
                  (for/fold ([told told]) ([i (in-range at (+ at n))])
                    (define p (lower-bound kept i))
                    (define was? (and (< p (vector-length kept)) (= (vector-ref kept p) i)))
                    (define now? (kept-at-last? i was?))
                    (cond [(and was? now?) (cons (items-change 'update p 1 #f) told)]
                          [was? (set! kept (vector-splice kept p (add1 p) (vector))) (cons (items-change 'remove p 1 #f) told)]
                          [now? (set! kept (vector-splice kept p p (vector i))) (cons (items-change 'insert p 1 #f) told)]
                          [else told])))])])))
  ;; Another keep?: the difference between what was kept and what is, as removes and inserts, when it is few.
  (define (retune!)
    (define old kept)
    (set! kept (all-kept))
    (define n-old (vector-length old)) (define n-new (vector-length kept))
    (let loop ([a 0] [b 0] [at 0] [told '()] [runs 0])
      (define (run kind len) (cons (items-change kind at len #f) told))
      (cond
        [(> runs 128) #f]
        [(and (= a n-old) (= b n-new)) (reverse told)]
        [(and (< a n-old) (< b n-new) (= (vector-ref old a) (vector-ref kept b))) (loop (add1 a) (add1 b) (add1 at) told runs)]
        [(and (< a n-old) (or (= b n-new) (< (vector-ref old a) (vector-ref kept b))))
         ;; a run of items kept no more
         (define end (let more ([e (add1 a)])
                       (if (and (< e n-old) (or (= b n-new) (< (vector-ref old e) (vector-ref kept b)))) (more (add1 e)) e)))
         (loop end b at (run 'remove (- end a)) (add1 runs))]
        [else
         (define end (let more ([e (add1 b)])
                       (if (and (< e n-new) (or (= a n-old) (< (vector-ref kept e) (vector-ref old a)))) (more (add1 e)) e)))
         (loop a end (+ at (- end b)) (run 'insert (- end b)) (add1 runs))])))
  (following source (list keep?)
             #:build! (lambda () (set! kept (all-kept)))
             #:translate! translate! #:retune! retune!
             #:count (lambda () (vector-length kept))
             #:ref (lambda (i) (items-ref source (vector-ref kept i)))))

;; sort. order: the source's indices in sorted order; keys: each one's key, alongside. Items whose keys are
;; equal are in the source's order, so the order is total and the same whether it was made at once or a change
;; at a time.
(define (items-sort less? xs #:key [key values])
  (define source (direct xs))
  (define order (vector)) (define keys (vector))
  (define (build!)
    (define less (value-now less?))
    (define pairs (sort (for/list ([i (in-range (items-count source))]) (cons (key (items-ref source i)) i)) less #:key car))
    (set! order (for/vector #:length (length pairs) ([p (in-list pairs)]) (cdr p)))
    (set! keys (for/vector #:length (length pairs) ([p (in-list pairs)]) (car p))))
  ;; where the item at source index i with key k goes
  (define (place less k i)
    (let loop ([lo 0] [hi (vector-length keys)])
      (cond [(= lo hi) lo]
            [else (define mid (quotient (+ lo hi) 2))
                  (define k-mid (vector-ref keys mid))
                  (if (or (less k-mid k) (and (not (less k k-mid)) (< (vector-ref order mid) i)))
                      (loop (add1 mid) hi)
                      (loop lo mid))])))
  (define (put! p i k) (set! order (vector-splice order p p (vector i))) (set! keys (vector-splice keys p p (vector k))))
  (define (take! p) (set! order (vector-splice order p (add1 p) (vector))) (set! keys (vector-splice keys p (add1 p) (vector))))
  (define (position-of i) (for/first ([o (in-vector order)] [p (in-naturals)] #:when (= o i)) p))
  (define (translate! changes)
    (cond [(more-than? one-by-one changes '(insert remove update move)) (build!) #f]
          [else (translate-each! changes)]))
  (define (translate-each! changes)
    (define less (value-now less?))
    (let loop ([cs changes] [told '()])
      (cond
        [(null? cs) (reverse told)]
        [else
         (define c (car cs)) (define later (cdr cs))
         (define at (items-change-at c)) (define n (items-change-count c))
         (define (arrive i told)      ; the item now at i comes into the order, if it is still there at last
           (define last-i (index-at-last i later))
           (cond [last-i (define k (key (items-ref source last-i)))
                         (define p (place less k i))
                         (put! p i k)
                         (cons (items-change 'insert p 1 #f) told)]
                 [else told]))
         ;; the item at i, in the order at p with key k, goes where it now belongs
         (define (settle i p k told update?)
           (take! p)
           (define p* (place less k i))
           (put! p* i k)
           (let ([told (if (= p p*) told (cons (items-change 'move p 1 p*) told))])
             (if update? (cons (items-change 'update p* 1 #f) told) told)))
         (case (items-change-kind c)
           [(insert)
            (for ([p (in-range (vector-length order))] #:when (>= (vector-ref order p) at))
              (vector-set! order p (+ (vector-ref order p) n)))
            (loop later (for/fold ([told told]) ([i (in-range at (+ at n))]) (arrive i told)))]
           [(remove)
            (define gone (for/list ([o (in-vector order)] [p (in-naturals)] #:when (and (>= o at) (< o (+ at n)))) p))
            (define told* (for/fold ([told told]) ([p (in-list (reverse gone))]) (take! p) (cons (items-change 'remove p 1 #f) told)))
            (for ([p (in-range (vector-length order))] #:when (>= (vector-ref order p) (+ at n)))
              (vector-set! order p (- (vector-ref order p) n)))
            (loop later told*)]
           [(move)
            ;; the items that moved may now stand elsewhere among those with their key
            (for ([p (in-range (vector-length order))]) (vector-set! order p (items-index-after (vector-ref order p) c)))
            (define to (items-change-to c))
            (loop later (for/fold ([told told]) ([i (in-range to (+ to n))])
                          (define p (position-of i))
                          (if p (settle i p (vector-ref keys p) told #f) told)))]
           [else
            (loop later
                  (for/fold ([told told]) ([i (in-range at (+ at n))])
                    (define p (position-of i))
                    (define last-i (index-at-last i later))
                    (cond
                      [(not p) (arrive i told)]
                      [(not last-i) told]          ; it goes later: the remove tells it
                      [else (settle i p (key (items-ref source last-i)) told #t)])))])])))
  (following source (list less?)
             #:build! build! #:translate! translate!
             #:retune! (lambda () (build!) #f)        ; another order: every row moves
             #:count (lambda () (vector-length order))
             #:ref (lambda (i) (items-ref source (vector-ref order i)))))

;; map: the source's items, each through f when it is read; its changes are the source's.
(define (items-map f xs)
  (define source (direct xs))
  (derived (lambda () (items-count source))
           (lambda (i) (f (items-ref source i)))
           (items-revision source)
           (lambda (rev) (items-changes-since source rev))
           (items-arriving source)))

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
