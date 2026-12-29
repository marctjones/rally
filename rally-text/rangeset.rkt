#lang racket/base
;; A persistent interval tree of ranges, the structure under text properties and decoration sets.
;; An AVL tree ordered by each range's start, every node caching
;; the largest end in its subtree, and every node carrying a shift that applies to its whole subtree.
;; So mapping through an edit touches only what the edit touches: ranges wholly after it move by
;; adding to one node's shift, ranges wholly before it are shared, and only the k ranges that meet it
;; are mapped one by one: O((k + 1) log n) per replaced range, not O(n).
;;
;; A range is an `ent`: from, to (from <= to) and a value. Ranges with equal starts keep the order
;; they were added in.
(require "changes.rkt")
(provide (struct-out ent) rangeset? empty-rangeset rangeset-insert rangeset-insert* rangeset->list
         rangeset-count rangeset-overlapping rangeset-map rangeset-filter rangeset-max-depth
         list->rangeset sorted-list->rangeset rangeset-remove-starting rangeset-at rangeset-differences rangeset-with)

(struct ent (from to value) #:transparent)
;; ent is in this node's frame: its real positions add this node's delta and every ancestor's.
(struct rnode (left right ent delta maxto height size) #:authentic)
(struct rangeset (root) #:authentic)

(define empty-rangeset (rangeset #f))

(define (h n) (if n (rnode-height n) 0))
(define (sz n) (if n (rnode-size n) 0))
;; The largest end in n's subtree, in its parent's frame.
(define (mx n) (if n (+ (rnode-maxto n) (rnode-delta n)) -1))

(define (mk l e r)
  (rnode l r e 0 (max (ent-to e) (mx l) (mx r)) (add1 (max (h l) (h r))) (+ 1 (sz l) (sz r))))

(define (shift-ent e d) (if (zero? d) e (ent (+ (ent-from e) d) (+ (ent-to e) d) (ent-value e))))
(define (shift n d)
  (if (or (not n) (zero? d)) n
      (rnode (rnode-left n) (rnode-right n) (rnode-ent n) (+ (rnode-delta n) d) (rnode-maxto n) (rnode-height n) (rnode-size n))))
;; The same subtree with its own shift moved down to its children, so its fields are real.
(define (push n)
  (define d (rnode-delta n))
  (if (zero? d) n
      (rnode (shift (rnode-left n) d) (shift (rnode-right n) d) (shift-ent (rnode-ent n) d) 0
             (+ (rnode-maxto n) d) (rnode-height n) (rnode-size n))))

;; ---- AVL join and split ---------------------------------------------------------------------------

;; Every range in l starts no later than e, and every range in r no earlier.
(define (join3 l e r)
  (cond
    [(> (h l) (add1 (h r))) (let ([l (push l)]) (bal (rnode-left l) (rnode-ent l) (join3 (rnode-right l) e r)))]
    [(> (h r) (add1 (h l))) (let ([r (push r)]) (bal (join3 l e (rnode-left r)) (rnode-ent r) (rnode-right r)))]
    [else (mk l e r)]))

(define (bal l e r)
  (cond
    [(> (h l) (add1 (h r)))
     (define l* (push l))
     (define ll (rnode-left l*))
     (define lr (rnode-right l*))
     (if (>= (h ll) (h lr))
         (mk ll (rnode-ent l*) (mk lr e r))
         (let ([lr (push lr)]) (mk (mk ll (rnode-ent l*) (rnode-left lr)) (rnode-ent lr) (mk (rnode-right lr) e r))))]
    [(> (h r) (add1 (h l)))
     (define r* (push r))
     (define rl (rnode-left r*))
     (define rr (rnode-right r*))
     (if (>= (h rr) (h rl))
         (mk (mk l e rl) (rnode-ent r*) rr)
         (let ([rl (push rl)]) (mk (mk l e (rnode-left rl)) (rnode-ent rl) (mk (rnode-right rl) (rnode-ent r*) rr))))]
    [else (mk l e r)]))

;; The ranges starting at or before x, and those starting after it.
(define (split-le t x)
  (cond
    [(not t) (values #f #f)]
    [else
     (define n (push t))
     (if (<= (ent-from (rnode-ent n)) x)
         (let-values ([(a b) (split-le (rnode-right n) x)]) (values (join3 (rnode-left n) (rnode-ent n) a) b))
         (let-values ([(a b) (split-le (rnode-left n) x)]) (values a (join3 b (rnode-ent n) (rnode-right n)))))]))

(define (split-last t)
  (define n (push t))
  (if (rnode-right n)
      (let-values ([(rest e) (split-last (rnode-right n))]) (values (join3 (rnode-left n) (rnode-ent n) rest) e))
      (values (rnode-left n) (rnode-ent n))))

(define (join2 l r)
  (cond [(not l) r] [(not r) l] [else (let-values ([(l* e) (split-last l)]) (join3 l* e r))]))

(define (insert t e) (let-values ([(l r) (split-le t (ent-from e))]) (join3 l e r)))

;; Removes every range ending at or after o; returns what is left and those ranges, in order.
(define (extract t o)
  (cond
    [(or (not t) (< (mx t) o)) (values t '())]
    [else
     (define n (push t))
     (define-values (l a) (extract (rnode-left n) o))
     (define-values (r b) (extract (rnode-right n) o))
     (define e (rnode-ent n))
     (if (>= (ent-to e) o)
         (values (join2 l r) (append a (list e) b))
         (values (join3 l e r) (append a b)))]))

;; ---- the public operations ------------------------------------------------------------------------

(define (rangeset-insert s e)
  (unless (and (ent? e) (exact-nonnegative-integer? (ent-from e)) (exact-integer? (ent-to e)) (<= (ent-from e) (ent-to e)))
    (raise-argument-error 'rangeset-insert "an ent with 0 <= from <= to" e))
  (rangeset (insert (rangeset-root s) e)))
(define (rangeset-insert* s es) (for/fold ([s s]) ([e es]) (rangeset-insert s e)))
(define (list->rangeset es) (rangeset-insert* empty-rangeset es))
;; From ranges already in order of their starts: built balanced in one pass, O(n), not n inserts.
(define (sorted-list->rangeset es)
  (define v (list->vector es))
  (for ([i (in-range 1 (vector-length v))])
    (unless (<= (ent-from (vector-ref v (sub1 i))) (ent-from (vector-ref v i)))
      (raise-argument-error 'sorted-list->rangeset "ranges in order of their starts" es)))
  (rangeset (let build ([lo 0] [hi (vector-length v)])
              (and (< lo hi)
                   (let ([mid (quotient (+ lo hi) 2)])
                     (mk (build lo mid) (vector-ref v mid) (build (add1 mid) hi)))))))

(define (rangeset-count s) (sz (rangeset-root s)))
(define (rangeset-max-depth s) (h (rangeset-root s)))

(define (rangeset->list s)
  (let walk ([t (rangeset-root s)] [d 0] [acc '()])
    (cond
      [(not t) acc]
      [else
       (define d* (+ d (rnode-delta t)))
       (walk (rnode-left t) d* (cons (shift-ent (rnode-ent t) d*) (walk (rnode-right t) d* acc)))])))

;; The ranges whose value passes, in order. It looks at each, and makes nothing of the others.
(define (rangeset-with s keep?)
  (let walk ([t (rangeset-root s)] [d 0] [acc '()])
    (cond
      [(not t) acc]
      [else
       (define d* (+ d (rnode-delta t)))
       (define after (walk (rnode-right t) d* acc))
       (walk (rnode-left t) d* (if (keep? (ent-value (rnode-ent t))) (cons (shift-ent (rnode-ent t) d*) after) after))])))

;; The ranges that meet from..to: start at or before to and end at or after from. Inclusive at both
;; ends, so a caller decides about ranges that only touch (and empty ranges, widgets, at an edge).
(define (rangeset-overlapping s from to)
  (let walk ([t (rangeset-root s)] [d 0] [acc '()])
    (cond
      [(or (not t) (< (+ (mx t) d) from)) acc]
      [else
       (define d* (+ d (rnode-delta t)))
       (define e (shift-ent (rnode-ent t) d*))
       (cond
         [(> (ent-from e) to) (walk (rnode-left t) d* acc)]
         [else
          (define right (walk (rnode-right t) d* acc))
          (walk (rnode-left t) d* (if (>= (ent-to e) from) (cons e right) right))])])))

(define (rangeset-filter s keep?) (list->rangeset (filter keep? (rangeset->list s))))

;; The ranges starting in from..to (to excluded) taken out: (values what is left, those ranges in
;; order). Two splits and a join, O(log n + k), where rangeset-filter is O(n): a code colorer's batch
;; replaces the marks of one window of a large file.
(define (rangeset-remove-starting s from to)
  (cond
    [(>= from to) (values s '())]
    [else
     (define-values (l rest) (split-le (rangeset-root s) (sub1 from)))
     (define-values (mid r) (split-le rest (sub1 to)))
     (values (rangeset (join2 l r)) (rangeset->list (rangeset mid)))]))

;; Maps every range through c. (mapper e map-pos inside-deletion?) gives the range's new ent, or #f
;; to drop it, for each range that meets a replaced range; map-pos is (pos side) -> pos for that
;; one replacement, and inside-deletion? says whether a position is strictly inside the text it
;; deleted. Replacements are taken from the last to the first, so each one's offsets are still the
;; old document's; for a canonical change set that is the same as mapping through all of it.
(define (rangeset-map s c mapper)
  (define-values (root _)
    (for/fold ([t (rangeset-root s)] [_ #f]) ([r (in-list (reverse (changes-ranges c)))])
      (define o (car r))
      (define end (cadr r))
      (define i (caddr r))
      (define delta (- i (- end o)))
      (define (map-pos pos side)
        (cond [(< pos o) pos] [(> pos end) (+ pos delta)] [(eq? side 'before) o] [else (+ o i)]))
      (define (inside? pos) (< o pos end))
      (define-values (left right) (split-le t end))
      (define-values (left* hit) (extract left o))
      (define left** (for/fold ([t left*]) ([e (in-list hit)])
                       (define e2 (mapper e map-pos inside?))
                       (if e2 (insert t e2) t)))
      (values (join2 left** (shift right delta)) #f)))
  (rangeset root))

;; For disjoint ranges (text-style runs): the range with from <= pos < to, or #f, and the least start after
;; pos, or #f. One walk down, O(log n).
(define (rangeset-at s pos)
  (let walk ([t (rangeset-root s)] [d 0] [hit #f] [next #f])
    (cond
      [(not t) (values hit next)]
      [else
       (define d* (+ d (rnode-delta t)))
       (define e (shift-ent (rnode-ent t) d*))
       (if (<= (ent-from e) pos)
           (walk (rnode-right t) d* (if (< pos (ent-to e)) e hit) next)
           (walk (rnode-left t) d* hit (ent-from e)))])))

;; Where a and b say different things: a list of (cons from to), in order of their starts. key gives of a range's value what counts,
;; compared with equal?, or #f for a range that does not count. Sets made from one another by edits share most of their trees, and
;; what both have at the same places is passed over unread, so it costs O((k + 1) log n) for k ranges that differ; two sets made
;; apart are read whole. Of one that only got longer or shorter, the stretch that came or went is told, not all of it.
(define (rangeset-differences a b key)
  ;; what is still to compare of each, in order: ranges, and subtrees as (cons node shift)
  (define (opened l)
    (define n (caar l))
    (define d (+ (cdar l) (rnode-delta n)))
    (define (part n) (if n (list (cons n d)) '()))
    (append (part (rnode-left n)) (list (shift-ent (rnode-ent n) d)) (part (rnode-right n)) (cdr l)))
  (define (whole s) (if (rangeset-root s) (list (cons (rangeset-root s) 0)) '()))
  (define (alike? x y)
    (define m (car x)) (define n (car y))
    (and (eqv? (+ (cdr x) (rnode-delta m)) (+ (cdr y) (rnode-delta n)))
         (or (eq? m n) (and (eq? (rnode-ent m) (rnode-ent n)) (eq? (rnode-left m) (rnode-left n)) (eq? (rnode-right m) (rnode-right n))))))
  (define (place e) (cons (ent-from e) (ent-to e)))
  (define (between p q) (if (= p q) '() (list (cons (min p q) (max p q)))))
  (let loop ([as (whole a)] [bs (whole b)] [out '()])
    (define x (and (pair? as) (car as))) (define y (and (pair? bs) (car bs)))
    (define kx (and (ent? x) (key (ent-value x)))) (define ky (and (ent? y) (key (ent-value y))))
    (cond
      [(and (pair? x) (pair? y))
       (define hx (h (car x))) (define hy (h (car y)))
       (cond [(alike? x y) (loop (cdr as) (cdr bs) out)]
             ;; the taller one is opened first, since the other may be a part of it
             [else (loop (if (>= hx hy) (opened as) as) (if (>= hy hx) (opened bs) bs) out)])]
      [(pair? x) (loop (opened as) bs out)]
      [(pair? y) (loop as (opened bs) out)]
      [(not (or x y)) (reverse out)]
      ;; What does not count is passed over in step on both sides too, and what counts does not wait for its like beyond its own end: a walk that
      ;; runs ahead finds nothing shared any more (rally #530)
      [(and x y (not kx) (not ky))
       (define d (- (ent-from x) (ent-from y)))
       (loop (if (<= d 0) (cdr as) as) (if (>= d 0) (cdr bs) bs) out)]
      [(and x (not kx) (not (and y (> (ent-from x) (ent-to y))))) (loop (cdr as) bs out)]
      [(and y (not ky) (not (and x (> (ent-from y) (ent-to x))))) (loop as (cdr bs) out)]
      [(and x y (equal? kx ky) (<= (ent-from x) (ent-to y)) (<= (ent-from y) (ent-to x)))
       (loop (cdr as) (cdr bs) (append (between (ent-to x) (ent-to y)) (between (ent-from x) (ent-from y)) out))]
      [(or (not y) (and x (<= (ent-from x) (ent-from y)))) (loop (cdr as) bs (cons (place x) out))]
      [else (loop as (cdr bs) (cons (place y) out))])))

;; Every broken invariant, as strings; '() when the tree is sound (for tests).
(provide rangeset-invariant-errors)
(define (rangeset-invariant-errors s)
  (define errs '())
  (define (err! m) (set! errs (cons m errs)))
  (let check ([t (rangeset-root s)] [d 0])
    (when t
      (define d* (+ d (rnode-delta t)))
      (define l (rnode-left t))
      (define r (rnode-right t))
      (unless (<= (abs (- (h l) (h r))) 1) (err! "out of balance"))
      (unless (= (rnode-height t) (add1 (max (h l) (h r)))) (err! "wrong height"))
      (unless (= (rnode-size t) (+ 1 (sz l) (sz r))) (err! "wrong size"))
      (unless (= (rnode-maxto t) (max (ent-to (rnode-ent t)) (mx l) (mx r))) (err! "wrong largest end"))
      (check l d*)
      (check r d*)))
  (define starts (map ent-from (rangeset->list s)))
  (unless (equal? starts (sort starts <)) (err! "not sorted by start"))
  (remove-duplicates errs))
(require (only-in racket/list remove-duplicates))
