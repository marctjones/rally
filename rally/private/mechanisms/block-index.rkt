#lang racket/base
;; What is known of the blocks of a long text, in its order: how many characters and rows each has, and how high it is (layer 2;
;; docs/DESIGN.md section 11, C2, "Heights"; rally #467). A balanced tree, as the text itself is (rally-text/rope.rkt): every node has the sums
;; of what is under it, and a change makes a new tree that shares every part it did not touch.
;;
;;   (measured chars breaks rows height joined? shape sized boxed? reached age)   a block that was laid out
;;       chars     from its start to the next block's
;;       breaks    how many of the text's line breaks are among them
;;       joined?   whether the next block goes on from this one: the same paragraph, or a table's row under a cell merged over both. What
;;                 changes one of such a chain may change them all
;;       shape     of a table's row, what its height goes by beside its own text (text-flow.rkt), else #f
;;       sized     (listof (cons element size)), the elements in it and how large it was told each is
;;       boxed?    whether its height goes by the blocks beside it too, as in a paragraph's box
;;       reached   what reaches into it from above of what stands beside the text (rally #537)
;;       age       which laying out it is of. One older than the tree's owner asks for is taken for an estimate
;;   (gap chars)   a stretch of which nothing is known
;;
;;   (index-of-gap chars)  an index that knows nothing yet
;;   (index-splice ix from to parts)    parts, a list of blocks and gaps, in place of from..to. What is left of a block that is cut is a gap
;;   (index-touched ix from to)         -> from and to, each moved out to the edge of the blocks that touch the stretch and are joined to those
;;   (index-at ix pos)                  -> the block or gap that has pos, and the sums before it
;;   (index-find ix past?)              -> the first block or gap that ends where past? holds, a question of the sums up to there; for a
;;                                      question that goes from no to yes only once
;;   (index-first-unsure ix from age)   -> where the first gap, or block older than age, at or after from starts, or #f
;;
;; Positions are of characters. Every position belongs to one block, so an index has at least one character: whoever lays a text out
;; counts its end as one more (flow-heights.rkt).
(require racket/list)
(provide (struct-out measured) (struct-out gap) (struct-out sums) no-sums sums-add
         index-of-gap index-sums index-splice index-touched index-at index-find index-first-unsure index-parts index-sized
         index-invariant-errors)

(struct measured (chars breaks rows height joined? shape sized boxed? reached age) #:transparent)
(struct gap (chars) #:transparent)
;; gap-chars: of the characters, those in gaps. breaks, rows, height: of the blocks alone
(struct sums (chars breaks rows height gap-chars) #:transparent)
(define no-sums (sums 0 0 0 0 0))
(define (sums-add a b)
  (sums (+ (sums-chars a) (sums-chars b)) (+ (sums-breaks a) (sums-breaks b)) (+ (sums-rows a) (sums-rows b))
        (+ (sums-height a) (sums-height b)) (+ (sums-gap-chars a) (sums-gap-chars b))))

;; oldest: the least age under it, -1 for a gap. sized?: whether a block under it has elements
(struct node (left right sums oldest sized? depth) #:authentic)

(define (sums-of t)
  (cond [(node? t) (node-sums t)]
        [(gap? t) (sums (gap-chars t) 0 0 0 (gap-chars t))]
        [else (sums (measured-chars t) (measured-breaks t) (measured-rows t) (measured-height t) 0)]))
(define (chars-of t) (cond [(node? t) (sums-chars (node-sums t))] [(gap? t) (gap-chars t)] [else (measured-chars t)]))
(define (oldest-of t) (cond [(node? t) (node-oldest t)] [(gap? t) -1] [else (measured-age t)]))
(define (sized-in? t) (cond [(node? t) (node-sized? t)] [(gap? t) #f] [else (pair? (measured-sized t))]))
(define (depth-of t) (if (node? t) (node-depth t) 0))
(define index-sums sums-of)

(define (join-two l r)
  (node l r (sums-add (sums-of l) (sums-of r)) (min (oldest-of l) (oldest-of r)) (or (sized-in? l) (sized-in? r)) (add1 (max (depth-of l) (depth-of r)))))
;; l and r, whose depths differ by two at most, as one tree
(define (balanced l r)
  (define dl (depth-of l)) (define dr (depth-of r))
  (cond
    [(> dl (add1 dr))
     (define-values (a b) (values (node-left l) (node-right l)))
     (if (>= (depth-of a) (depth-of b))
         (join-two a (join-two b r))
         (join-two (join-two a (node-left b)) (join-two (node-right b) r)))]
    [(> dr (add1 dl))
     (define-values (a b) (values (node-left r) (node-right r)))
     (if (>= (depth-of b) (depth-of a))
         (join-two (join-two l a) b)
         (join-two (join-two l (node-left a)) (join-two (node-right a) b)))]
    [else (join-two l r)]))
;; Two trees, either of which may be #f for none, of any depths.
(define (joined l r)
  (cond [(not l) r]
        [(not r) l]
        [(> (depth-of l) (add1 (depth-of r))) (balanced (node-left l) (joined (node-right l) r))]
        [(> (depth-of r) (add1 (depth-of l))) (balanced (joined l (node-left r)) (node-right r))]
        [else (join-two l r)]))
(define (tree-of parts)
  (define v (list->vector parts))
  (let build ([lo 0] [hi (vector-length v)])
    (case (- hi lo)
      [(0) #f]
      [(1) (vector-ref v lo)]
      [else (define mid (quotient (+ lo hi) 2)) (join-two (build lo mid) (build mid hi))])))

(define (index-of-gap chars) (gap chars))

;; What is before pos and what is from there on, each #f for nothing. A block that pos cuts is two gaps then.
(define (split t pos)
  (cond
    [(not t) (values #f #f)]
    [(<= pos 0) (values #f t)]
    [(>= pos (chars-of t)) (values t #f)]
    [(node? t)
     (define left (chars-of (node-left t)))
     (cond [(<= pos left) (define-values (a b) (split (node-left t) pos)) (values a (joined b (node-right t)))]
           [else (define-values (a b) (split (node-right t) (- pos left))) (values (joined (node-left t) a) b)])]
    [else (values (gap pos) (gap (- (chars-of t) pos)))]))
(define (first-part t) (if (node? t) (first-part (node-left t)) t))
(define (last-part t) (if (node? t) (last-part (node-right t)) t))

;; Gaps that meet become one, so that there are no more of them than changes left.
(define (index-splice ix from to parts)
  (define-values (before rest) (split ix from))
  (define-values (_gone after) (split rest (- to from)))
  ;; up to two gaps at each side: what is left of a block that was cut, and one that was there
  (define-values (before* all)
    (let loop ([before before] [all parts])
      (define p (and before (last-part before)))
      (cond [(gap? p) (define-values (rest _p) (split before (- (chars-of before) (gap-chars p)))) (loop rest (cons p all))]
            [else (values before all)])))
  (define-values (after* ends)
    (let loop ([after after] [ends '()])
      (define p (and after (first-part after)))
      (cond [(gap? p) (define-values (_p rest) (split after (gap-chars p))) (loop rest (cons p ends))]
            [else (values after ends)])))
  (joined (joined before* (tree-of (merge-gaps (append all ends)))) after*))
(define (merge-gaps parts)
  (foldr (lambda (p rest)
           (cond [(and (gap? p) (= 0 (gap-chars p))) rest]
                 [(and (gap? p) (pair? rest) (gap? (car rest))) (cons (gap (+ (gap-chars p) (gap-chars (car rest)))) (cdr rest))]
                 [else (cons p rest)]))
         '() parts))

;; -> the block or gap with pos in it, the last one for a place past the end, and the sums before it
(define (index-at ix pos)
  (let loop ([t ix] [pos pos] [before no-sums])
    (cond [(node? t)
           (define left (chars-of (node-left t)))
           (if (< pos left)
               (loop (node-left t) pos before)
               (loop (node-right t) (- pos left) (sums-add before (sums-of (node-left t)))))]
          [else (values t before)])))
;; -> the same of the first that past? says yes of, given the sums up to its end; the last one when there is none
(define (index-find ix past?)
  (let loop ([t ix] [before no-sums])
    (cond [(node? t)
           (define left (sums-add before (sums-of (node-left t))))
           (if (past? left) (loop (node-left t) before) (loop (node-right t) left))]
          [else (values t before)])))

(define (index-touched ix from to)
  (define end (chars-of ix))
  ;; the block that has the character before a place, and where it starts
  (define (part-before pos) (let-values ([(p before) (index-at ix (sub1 pos))]) (values p (sums-chars before))))
  (define a
    (let back ([a (let-values ([(p before) (index-at ix from)]) (if (gap? p) from (sums-chars before)))] [touches? #t])
      (cond
        [(<= a 0) 0]
        [else
         (define-values (p start) (part-before a))
         ;; the block that ends where the stretch starts touches it; the ones before are only joined
         (if (and (measured? p) (or (measured-joined? p) (and touches? (= a from)))) (back start #f) a)])))
  (define b
    (let on ([b to] [touches? #t])
      (cond
        [(>= b end) end]
        [else
         (define-values (p before) (index-at ix b))
         (define start (sums-chars before))
         (cond [(gap? p) b]
               [(or touches? (let-values ([(q _start) (part-before b)]) (and (measured? q) (measured-joined? q)))) (on (+ start (measured-chars p)) #f)]
               [else b])])))
  (values a b))

(define (index-first-unsure ix from age)
  (let loop ([t ix] [at 0])
    (cond [(or (>= (oldest-of t) age) (<= (+ at (chars-of t)) from)) #f]
          [(node? t) (or (loop (node-left t) at) (loop (node-right t) (+ at (chars-of (node-left t)))))]
          [else at])))

;; The blocks and gaps that have some of from..to, each as (cons where it starts, itself).
(define (index-parts ix [from 0] [to (chars-of ix)])
  (let loop ([t ix] [at 0] [out '()])
    (cond [(or (>= at to) (<= (+ at (chars-of t)) from)) out]
          [(node? t) (loop (node-left t) at (loop (node-right t) (+ at (chars-of (node-left t))) out))]
          [else (cons (cons at t) out)])))
;; Those with elements in them.
(define (index-sized ix)
  (let loop ([t ix] [at 0] [out '()])
    (cond [(not (sized-in? t)) out]
          [(node? t) (loop (node-left t) at (loop (node-right t) (+ at (chars-of (node-left t))) out))]
          [else (cons (cons at t) out)])))

;; Every broken invariant, as strings; '() when the tree is sound (for tests).
(define (index-invariant-errors ix)
  (define errors '())
  (define (wrong! what) (set! errors (cons what errors)))
  (let check ([t ix])
    (cond
      [(node? t)
       (define-values (l r) (values (node-left t) (node-right t)))
       (check l) (check r)
       (unless (<= (abs (- (depth-of l) (depth-of r))) 1) (wrong! "out of balance"))
       (unless (= (depth-of t) (add1 (max (depth-of l) (depth-of r)))) (wrong! "wrong depth"))
       (unless (equal? (sums-of t) (sums-add (sums-of l) (sums-of r))) (wrong! "wrong sums"))
       (unless (= (oldest-of t) (min (oldest-of l) (oldest-of r))) (wrong! "wrong age"))]
      [(not (positive? (chars-of t))) (wrong! "an empty block or gap")]))
  (define parts (map cdr (index-parts ix)))
  (for ([a (in-list parts)] [b (in-list (cdr parts))]) (when (and (gap? a) (gap? b)) (wrong! "two gaps that meet")))
  (remove-duplicates errors))
