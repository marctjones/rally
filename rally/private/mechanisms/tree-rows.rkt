#lang racket/base
;; The rows of a tree that is open here and there, kept up with its data (layer 2; design §11, "one list view"): what item-source.rkt has
;; behind the rows of a tree source. It is told what an item is, and knows nothing else of a source.
;;
;;   (make-tree-rows roots row-of has-children?)    roots: items (items.rkt)
;;       row-of: (item depth) -> its source-row, and its children, items too, when it is open, else #f. has-children?: (item) -> boolean
;;   (tree-rows-count t)  (tree-rows-ref t i) -> source-row  (tree-rows-parent-index t i) -> index or #f
;;   (tree-rows-catch-up! t) -> what changed since it last was as the data is, as item-source.rkt's rows-changes! says it
;;   (tree-rows-turn! t i)   row i's item was opened or closed, which row-of knows by now -> what changed, as above; not while the rows are
;;                           behind the data
;;   (tree-rows-watch t)     the signals that change when the data does, the same list until a branch comes or goes
;;   (tree-rows-arriving t)  the signals of whether more may come
;;
;; One depth-first walk over the open branches makes the rows. Each is kept with the branch it is an item of, and
;; a branch knows its place among its parent's items and how many rows it has, so a change of a branch's items
;; is a change of a stretch of rows (rally #221): finding the stretch costs the open branches beside it and
;; beside those it is in, and chunked.rkt splices it.
;;
;; Below, in this order: the branches; walking the open ones into rows; putting rows in and taking them out; one change of a
;; branch's items as a change of the rows; catching up with all of them.
(require "../base/chunked.rkt" "items.rkt" (only-in "../tree/signal.rkt" signal-peek))
(provide (struct-out source-row) as-items arriving watching revision-now
         make-tree-rows tree-rows-count tree-rows-ref tree-rows-parent-index tree-rows-watch tree-rows-arriving tree-rows-catch-up! tree-rows-turn!)

(struct source-row (item key depth kind) #:transparent)

;; A list is copied into a vector once, so reading by position is fast; anything else is read where it is.
(define (as-items xs) (if (list? xs) (list->vector xs) xs))
(define (arriving xs) (let ([a (items-arriving xs)]) (if a (list a) '())))
(define (watching xs) (let ([rev (items-revision xs)]) (if rev (list rev) '())))
(define (revision-now xs) (let ([rev (items-revision xs)]) (and rev (signal-peek rev))))

;; The roots, or an open item's children. at: the item's index in parent. seen: the items' revision the rows are
;; as of. subs: the open branches among its items, in no order. size: the rows under it, its subs' with them.
(struct branch (items parent depth [at #:mutable] [seen #:mutable] [subs #:mutable] [size #:mutable] [live? #:mutable]))
(struct entry (row branch))
(define gone (string->uninterned-symbol "gone"))   ; for an item put in and, later in the same changes, taken out

(define (branch-offset b i)      ; how far below b's first row its item i is
  (for/fold ([n i]) ([sub (in-list (branch-subs b))] #:when (< (branch-at sub) i)) (+ n (branch-size sub))))
(define (branch-row b i)         ; the row of b's item i
  (define parent (branch-parent b))
  (+ (branch-offset b i) (if parent (add1 (branch-row parent (branch-at b))) 0)))
(define (branch-grow! b by)
  (when b (set-branch-size! b (+ (branch-size b) by)) (branch-grow! (branch-parent b) by)))
(define (branch-drop! b)         ; b and what is open under it are no longer shown
  (set-branch-live?! b #f)
  (for-each branch-drop! (branch-subs b)))
(define (branch-behind? b) (not (eqv? (revision-now (branch-items b)) (branch-seen b))))

;; entries: the rows, chunked. branches: every open one, and those dropped since they were last sorted out. signals: what to watch.
;; current?: #f once the rows can't be brought up to date: they are to be made again.
(struct tree (row-of has-children? [entries #:mutable] [branches #:mutable] [signals #:mutable] [current? #:mutable]))
(define (make-tree-rows roots row-of has-children?)
  (define t (tree row-of has-children? (list->chunked '()) '() '() #t))
  (define-values (_ entries) (open! t roots #f 0 '()))
  (set-tree-entries! t (list->chunked (reverse entries)))
  (sort-out-branches! t)
  t)

(define (tree-rows-count t) (chunked-count (tree-entries t)))
(define (tree-rows-ref t i) (entry-row (chunked-ref (tree-entries t) i)))
(define (tree-rows-parent-index t i)
  (define b (entry-branch (chunked-ref (tree-entries t) i)))
  (and (branch-parent b) (branch-row (branch-parent b) (branch-at b))))
(define (tree-rows-watch t) (tree-signals t))
(define (tree-rows-arriving t) (append-map* arriving (tree-branches t)))

;; ---- walking the open branches --------------------------------------------------------------------------------
;; The entries of b's items its, the first of them at from, put in front of acc last first; and the branches
;; that are open among them, which b is not told of.
(define (walk! t b its from acc)
  (for/fold ([acc acc] [subs '()]) ([it (in-list its)] [i (in-naturals from)])
    (cond
      [(eq? it gone) (values (cons (entry (source-row #f gone (branch-depth b) 'leaf) b) acc) subs)]
      [else
       (define-values (row children) ((tree-row-of t) it (branch-depth b)))
       (define with-row (cons (entry row b) acc))
       (cond [children (define-values (sub with-sub) (open! t children b i with-row))
                       (values with-sub (cons sub subs))]
             [else (values with-row subs)])])))
(define (open! t items parent at acc)
  (define b (branch items parent (if parent (add1 (branch-depth parent)) 0) at (revision-now items) '() 0 #t))
  (define its (items->list items))
  (define-values (entries subs) (walk! t b its 0 acc))
  (set-branch-subs! b subs)
  (set-branch-size! b (for/fold ([n (length its)]) ([sub (in-list subs)]) (+ n (branch-size sub))))
  (set-tree-branches! t (cons b (tree-branches t)))
  (values b entries))

;; ---- the rows changed ------------------------------------------------------------------------------------------
(define (splice! t at n new)     ; the entries new, a vector, in place of the n at at
  (set-tree-entries! t (chunked-splice (tree-entries t) at n new)))
(define (set-row! t i row)
  (set-tree-entries! t (chunked-set (tree-entries t) i (entry row (entry-branch (chunked-ref (tree-entries t) i))))))

;; What is told, newest first: changes of nothing left out, and updates that follow on made one.
(define (tell kind at n to told)
  (define before (and (pair? told) (car told)))
  (cond
    [(or (zero? n) (eqv? at to)) told]
    [(and before (eq? kind 'update) (eq? (items-change-kind before) 'update)
          (= at (+ (items-change-at before) (items-change-count before))))
     (cons (items-change 'update (items-change-at before) (+ (items-change-count before) n) #f) (cdr told))]
    [else (cons (items-change kind at n to) told)]))

;; ---- a change of a branch's items -------------------------------------------------------------------------------
;; b's items changed by c, and then by later; they are read as they are after all of those.
(define (apply-change! t b c later told)
  (define at (items-change-at c)) (define n (items-change-count c))
  (define (item-at-last i)
    (define last-i (for/fold ([i i]) ([c (in-list later)]) (and i (items-index-after i c))))
    (if last-i (items-ref (branch-items b) last-i) gone))
  (define (renumber-subs!)     ; where c takes them; those it takes out are dropped
    (set-branch-subs! b (for*/list ([sub (in-list (branch-subs b))]
                                    [to (in-value (items-index-after (branch-at sub) c))]
                                    #:when (or to (begin (branch-drop! sub) #f)))
                          (set-branch-at! sub to)
                          sub)))
  (define row (branch-row b at))
  (case (items-change-kind c)
    [(insert)
     (define-values (entries subs) (walk! t b (for/list ([i (in-range at (+ at n))]) (item-at-last i)) at '()))
     (define new (list->vector (reverse entries)))
     (renumber-subs!)
     (set-branch-subs! b (append subs (branch-subs b)))
     (splice! t row 0 new)
     (branch-grow! b (vector-length new))
     (tell 'insert row (vector-length new) #f told)]
    [(remove)
     (define len (- (branch-row b (+ at n)) row))
     (renumber-subs!)
     (splice! t row len (vector))
     (branch-grow! b (- len))
     (tell 'remove row len #f told)]
    [(move)
     (define len (- (branch-row b (+ at n)) row))
     (define moved (chunked-slice (tree-entries t) row (+ row len)))
     (renumber-subs!)          ; the moved ones are at (items-change-to c) or after, so are not counted before it
     (define to (branch-row b (items-change-to c)))
     (splice! t row len (vector))
     (splice! t to 0 moved)
     (tell 'move row len to told)]
    [else
     (for/fold ([told told]) ([i (in-range at (+ at n))])
       (define it (item-at-last i))
       (if (eq? it gone) told (update-item! t b i it told)))]))

;; b's item i is now it, or changed inside. What is open under it stays as it is when its children are the same
;; items and say how they change; otherwise they are read again, and what is told is where they differ.
(define (update-item! t b i it told)
  (define at (branch-row b i))
  (define old (for/first ([sub (in-list (branch-subs b))] #:when (= (branch-at sub) i)) sub))
  (define-values (row children) ((tree-row-of t) it (branch-depth b)))
  (cond
    [(if old
         (and children (eq? children (branch-items old)) (items-revision children))
         (not children))
     (set-row! t at row)
     (tell 'update at 1 #f told)]
    [else
     (define-values (sub entries) (if children (open! t children b i '()) (values #f '())))
     (define new (list->vector (reverse entries)))
     (define len (if old (branch-size old) 0))
     (define was (chunked-slice (tree-entries t) (add1 at) (+ at 1 len)))
     (when old (branch-drop! old))
     (set-branch-subs! b (let ([others (remq old (branch-subs b))]) (if sub (cons sub others) others)))
     (set-row! t at row)
     (splice! t (add1 at) len new)
     (define len* (vector-length new))
     (branch-grow! b (- len* len))
     (define shorter (min len len*))
     (define (same? i j)
       (define a (entry-row (vector-ref was i))) (define b (entry-row (vector-ref new j)))
       (and (= (source-row-depth a) (source-row-depth b)) (equal? (source-row-key a) (source-row-key b))))
     (define head (let loop ([n 0]) (if (and (< n shorter) (same? n n)) (loop (add1 n)) n)))
     (define tail
       (let loop ([n 0]) (if (and (< n (- shorter head)) (same? (- len n 1) (- len* n 1))) (loop (add1 n)) n)))
     (define from (+ at 1 head))
     (define in (- len* head tail))
     (tell 'update (+ from in) tail #f
           (tell 'insert from in #f
                 (tell 'remove from (- len head tail) #f
                       (tell 'update at (add1 head) #f told))))]))

;; Where row i is among the items of the branch it is an item of
(define (row-item-index b i)
  (define first-row (branch-row b 0))
  (for/fold ([n (- i first-row)]) ([sub (in-list (sort (branch-subs b) < #:key branch-at))])
    ;; n counts the rows under the open branches from this one on
    #:break (<= n (branch-at sub))
    (- n (branch-size sub))))
(define (tree-rows-turn! t i)
  (define b (entry-branch (chunked-ref (tree-entries t) i)))
  (define at (row-item-index b i))
  (set-tree-current?! t #f)                ; as in tree-rows-catch-up!
  (define told (update-item! t b at (items-ref (branch-items b) at) '()))
  (sort-out-branches! t)
  (set-tree-current?! t #t)
  (reverse told))

;; After b's items changed, the item b is under may have got its first child or lost its last.
(define (update-owner! t b told)
  (cond
    [(branch-parent b)
     (define at (branch-row (branch-parent b) (branch-at b)))
     (define row (tree-rows-ref t at))
     (define kind (if ((tree-has-children? t) (source-row-item row)) 'expanded 'leaf))
     (cond [(eq? kind (source-row-kind row)) told]
           [else (set-row! t at (struct-copy source-row row [kind kind]))
                 (tell 'update at 1 #f told)])]
    [else told]))

;; ---- catching up -----------------------------------------------------------------------------------------------
(define (sort-out-branches! t)
  (define branches (filter branch-live? (tree-branches t)))
  (set-tree-branches! t branches)
  (define now (append (append-map* watching branches) (append-map* arriving branches)))
  (unless (and (= (length now) (length (tree-signals t))) (andmap eq? now (tree-signals t))) (set-tree-signals! t now)))
(define (append-map* f bs) (for*/list ([b (in-list bs)] [x (in-list (f (branch-items b)))]) x))

;; The application's procedures run in here and may raise part of the way through: then the rows are neither
;; the old nor the new, and current? stays #f.
(define (tree-rows-catch-up! t)
  (define behind (if (tree-current? t) (filter branch-behind? (tree-branches t)) '()))
  (cond
    [(not (tree-current? t)) 'reset]
    [(null? behind) '()]
    [else
     (set-tree-current?! t #f)
     (let next ([bs behind] [told '()])
       (cond
         [(null? bs) (sort-out-branches! t) (set-tree-current?! t #t) (reverse told)]
         [(not (branch-live? (car bs))) (next (cdr bs) told)]    ; a change before took it out
         [else
          (define b (car bs))
          (define changes (items-changes-since (branch-items b) (branch-seen b)))
          (set-branch-seen! b (revision-now (branch-items b)))
          (if changes
              (next (cdr bs)
                    (update-owner! t b
                                   (let loop ([cs changes] [told told])
                                     (if (null? cs) told (loop (cdr cs) (apply-change! t b (car cs) (cdr cs) told))))))
              'reset)]))]))
