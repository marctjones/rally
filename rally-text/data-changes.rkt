#lang racket/base
;; Kinds of change (change.rkt) for the data an application most often holds, so that it writes none of its own:
;;
;;   list-change     a list: rows, slides, the items of an outline. By position, with a text's arithmetic
;;                   (changes.rkt): an item is to a list what a character is to a text.
;;   keyed-change    hashes, also one in another: settings, a form's fields, a table's cells. By path, a list of keys.
;;                   Two edits have nothing to do with one another unless one's path begins with the other's.
;;   value-change    anything at all, as the value before and the one after. Two of them cannot be told apart, so every
;;                   later step builds on the earlier ones and they are undone in order.
;;   parts-change    a vector whose places are each of some kind: a table is a list of rows beside a hash of cells.
;;
;; Of two keyed changes of one thing the later stands: undoing the earlier one alone leaves what was set since. That
;; loses nothing, for an undo is worked out from the steps as they were recorded and never from another undo
;; (history.rkt), so undoing the later one too gives what there was before both.
(require racket/generic racket/list (only-in racket/vector vector-copy) "change.rkt" "changes.rkt")
(provide list-change list-change? list-splice list-changes-between
         keyed-change keyed-change? keyed-set keyed-remove
         value-change value-change?
         parts-change parts-change?)

;; ---- lists ------------------------------------------------------------------------------------------

;; items: a change set whose insertions are vectors.
(struct items-change (items)
  #:transparent
  #:property prop:named-as (lambda (c original) (items-change (changes-plain (items-change-items original))))
  #:methods gen:change
  [(define (change-apply c l)
     (define v (list->vector l))
     (define items (items-change-items c))
     (unless (= (changes-length items) (vector-length v))
       (raise-arguments-error 'change-apply "the change is for a list of another length"
                              "change" (changes-length items) "list" (vector-length v)))
     (values (apply-items items l) (items-change (changes-invert/slice items (lambda (from to) (vector-copy v from to))))))
   (define (change-rebase a b [back #f])
     (cond [(items-change? b) (define-values (a* b*) (changes-rebase (items-change-items a) (items-change-items b)))
                              (values (items-change a*) (items-change b*))]
           [else (values #f #f)]))
   (define (change-compose a b [undone #f])
     (and (items-change? b)
          (items-change (if undone
                            (changes-compose-undo (items-change-items a) (items-change-items b) (items-change-items undone))
                            (changes-compose (items-change-items a) (items-change-items b))))))
   (define (change-depends? c back) (and (items-change? back) (changes-depend? (items-change-items c) (items-change-items back))))
   (define (change-joins? a b) (and (items-change? b) (changes-alike? (items-change-items a) (items-change-items b))))
   (define (change-empty? c) (changes-empty? (items-change-items c)))
   ;; a selection is the position of an item
   (define (change-map-selection c sel)
     (define items (items-change-items c))
     (if (and (exact-nonnegative-integer? sel) (<= sel (changes-length items))) (changes-map-pos items sel #:side 'after) sel))])
(define (list-change? v) (items-change? v))

(define (apply-items items l)
  (let loop ([rs (changes-replacements items)] [l l] [at 0])
    (cond [(null? rs) l]
          [else
           (define-values (from to new) (apply values (car rs)))
           (define-values (kept rest) (split-at l (- from at)))
           (append kept (if (string? new) '() (vector->list new)) (loop (cdr rs) (list-tail rest (- to from)) to))])))

;; splices: a list of (list from to items), each for the items from..to of a list of `len`, none overlapping another.
(define (list-change len splices)
  (define (splice? s)
    (and (list? s) (= (length s) 3) (exact-nonnegative-integer? (first s)) (exact-nonnegative-integer? (second s)) (list? (third s))))
  (unless (exact-nonnegative-integer? len) (raise-argument-error 'list-change "exact-nonnegative-integer?" len))
  (unless (and (list? splices) (andmap splice? splices)) (raise-argument-error 'list-change "a list of (list from to items)" splices))
  (items-change (changes/any len (for/list ([s (in-list splices)]) (list (first s) (second s) (list->vector (third s)))))))
(define (list-splice l from to items) (list-change (length l) (list (list from to items))))

;; One splice that makes the list new of old, as small as it can be. An item that is equal? to another is the same.
(define (list-changes-between old new)
  (define (shared a b) (let loop ([a a] [b b] [n 0]) (if (and (pair? a) (pair? b) (equal? (car a) (car b))) (loop (cdr a) (cdr b) (add1 n)) n)))
  (define start (shared old new))
  (define-values (a b) (values (list-tail old start) (list-tail new start)))
  (define end (shared (reverse a) (reverse b)))
  (list-splice old start (- (length old) end) (drop-right b end)))

;; ---- hashes, by path --------------------------------------------------------------------------------

(struct absent ())
(define none (absent))
;; What is set is kept in the shape of the data: a tree is a hash from a key to another tree, for what is set inside the hash there, or to a
;; put, for what is set there whole; `none` in one takes the key out. So two changes meet only where their keys do, and what one
;; of them sets elsewhere is never looked through (rally #744). No tree is empty but the whole of a change that does nothing.
(struct put (value) #:transparent)
(struct paths-change (tree)
  #:transparent
  #:methods gen:change
  [(define (change-apply c v)
     (define-values (v* back) (tree-apply (paths-change-tree c) v '()))
     (values v* (paths-change back)))
   (define (change-rebase a b [back #f])
     (if (paths-change? b)
         (let ([as (paths-change-tree a)] [bs (paths-change-tree b)])
           (values (paths-change (earlier-tree as bs)) (paths-change (later-tree bs as))))
         (values #f #f)))
   (define (change-compose a b [undone #f])
     (and (paths-change? b) (paths-change (tree-compose (paths-change-tree a) (paths-change-tree b) '()))))
   (define (change-depends? c back) (and (paths-change? back) (trees-meet? (paths-change-tree c) (paths-change-tree back))))
   (define (change-empty? c) (hash-empty? (paths-change-tree c)))])
(define (keyed-change? v) (paths-change? v))

;; tree with sub at k, or without k when nothing is left there
(define (tree-with tree k sub) (if (and (hash? sub) (hash-empty? sub)) (hash-remove tree k) (hash-set tree k sub)))
(define (value-with v k new) (if (absent? new) (hash-remove v k) (hash-set v k new)))
(define (no-hash who what above) (raise-arguments-error who what "path" (reverse above)))

;; -> the value with all of it set, and the tree that sets what was there. above: the keys that lead to v, the last first
(define (tree-apply tree v above)
  (unless (or (hash? v) (hash-empty? tree)) (no-hash 'change-apply "there is no hash to change at that path" above))
  (for/fold ([v* v] [back (hash)]) ([(k sub) (in-hash tree)])
    (cond
      [(put? sub)
       (define old (hash-ref v k none))
       (values (value-with v* k (put-value sub)) (if (equal? old (put-value sub)) back (hash-set back k (put old))))]
      [else
       (define-values (inner inner-back) (tree-apply sub (hash-ref v k #f) (cons k above)))
       (values (hash-set v* k inner) (tree-with back k inner-back))])))

;; One tree for two, the second made for the value after the first
(define (tree-compose a b above)
  (for/fold ([a a]) ([(k new) (in-hash b)])
    (define old (hash-ref a k #f))
    (hash-set a k
              (cond [(or (not old) (put? new)) new]
                    [(put? old) (put (set-inside (put-value old) new (lambda () (no-hash 'change-compose "the first change leaves no hash at that path" (cons k above)))))]
                    [else (tree-compose old new (cons k above))]))))
;; v with what a tree sets in it. Where v has no hash for that, what `otherwise` gives.
(define (set-inside v tree otherwise)
  (if (hash? v)
      (for/fold ([v v]) ([(k sub) (in-hash tree)])
        (cond [(put? sub) (value-with v k (put-value sub))]
              [else
               (define old (hash-ref v k #f))
               (define new (set-inside old sub otherwise))
               (if (eq? old new) v (hash-set v k new))]))
      (otherwise)))

;; Of two changes of one value, the earlier's tree as it is after the later's: what this sets again is gone, and what
;; it sets inside a hash that the earlier sets whole is taken in.
(define (earlier-tree tree later)
  (for/fold ([tree tree]) ([(k new) (in-hash later)])
    (define old (hash-ref tree k #f))
    (cond [(not old) tree]
          [(put? new) (hash-remove tree k)]
          [(put? old) (hash-set tree k (put (set-where-it-goes (put-value old) new)))]
          [else (tree-with tree k (earlier-tree old new))])))
(define (set-where-it-goes v tree)
  (cond [(not (hash? v)) v]
        [else
         (for/fold ([v v]) ([(k sub) (in-hash tree)])
           (cond [(put? sub) (value-with v k (put-value sub))]
                 [(hash? (hash-ref v k #f)) (hash-set v k (set-where-it-goes (hash-ref v k) sub))]
                 [else v]))]))
;; And the later's after the earlier's: all stands, but for what is inside something that the earlier left without its hash.
(define (later-tree tree earlier)
  (for/fold ([tree tree]) ([(k old) (in-hash earlier)])
    (define new (hash-ref tree k #f))
    (cond [(or (not new) (put? new)) tree]
          [(put? old) (tree-with tree k (tree-within new (put-value old)))]
          [else (tree-with tree k (later-tree new old))])))
(define (tree-within tree v)      ; the part of it that v has hashes for
  (if (hash? v)
      (for/fold ([tree tree]) ([(k sub) (in-hash tree)] #:unless (put? sub)) (tree-with tree k (tree-within sub (hash-ref v k #f))))
      (hash)))

;; Whether one sets what the other sets, or something inside it
(define (trees-meet? a b)
  (define-values (small large) (if (<= (hash-count a) (hash-count b)) (values a b) (values b a)))
  (for/or ([(k x) (in-hash small)])
    (define y (hash-ref large k #f))
    (and y (or (put? x) (put? y) (trees-meet? x y)))))

;; edits: what keyed-set and keyed-remove make.
(define (keyed-change . edits)
  (unless (andmap paths-change? edits) (raise-argument-error 'keyed-change "keyed changes" edits))
  (for/fold ([c (paths-change (hash))]) ([e (in-list edits)]) (change-compose c e)))
(module+ for-work (provide keyed-change-of-many keyed-change-paths))
;; For Rally's Work: sets, a list of (cons path value), and gone, a list of paths, of which none begins with another.
(define (keyed-change-of-many sets gone)
  (define (add tree path new)
    (define at (hash-ref tree (car path) #f))
    (when (and at (or (put? at) (null? (cdr path)))) (raise-arguments-error 'keyed-change "one path begins with another" "path" path))
    (hash-set tree (car path) (if (null? (cdr path)) (put new) (add (or at (hash)) (cdr path) new))))
  (paths-change (for/fold ([tree (for/fold ([tree (hash)]) ([s (in-list sets)]) (add tree (car s) (cdr s)))]) ([p (in-list gone)]) (add tree p none))))
(define (keyed-change-paths c)
  (let paths ([tree (paths-change-tree c)] [above '()] [found '()])
    (for/fold ([found found]) ([(k sub) (in-hash tree)])
      (if (put? sub) (cons (reverse (cons k above)) found) (paths sub (cons k above) found)))))
(define (check-path who path) (unless (and (pair? path) (list? path)) (raise-argument-error who "a non-empty list of keys" path)))
(define (one-put path new) (paths-change (for/fold ([sub (put new)]) ([k (in-list (reverse path))]) (hash k sub))))
(define (keyed-set path value) (check-path 'keyed-set path) (one-put path value))
(define (keyed-remove path) (check-path 'keyed-remove path) (one-put path none))

;; ---- whole values -----------------------------------------------------------------------------------

(struct whole-change (from to)
  #:transparent
  #:methods gen:change
  [(define (change-apply c v) (values (whole-change-to c) (whole-change (whole-change-to c) v)))
   (define (change-compose a b [undone #f]) (and (whole-change? b) (whole-change (whole-change-from a) (whole-change-to b))))
   (define (change-empty? c) (equal? (whole-change-from c) (whole-change-to c)))])
(define (value-change from to) (whole-change from to))
(define (value-change? v) (whole-change? v))

;; ---- several values side by side --------------------------------------------------------------------

(define (each-part f a b)
  (side-change (for/list ([p (in-list (side-change-parts a))] [q (in-list (side-change-parts b))]) (if (and p q) (f p q) p))))
;; parts: a list with a change, or #f for none, for each place of the vector.
(struct side-change (parts)
  #:transparent
  #:property prop:completed (lambda (c exact) (each-part change-completed c exact))
  #:property prop:named-as (lambda (c original) (each-part change-named-as c original))
  #:methods gen:change
  [(define/generic part-apply change-apply)
   (define/generic part-rebase change-rebase)
   (define/generic part-compose change-compose)
   (define/generic part-depends? change-depends?)
   (define/generic part-joins? change-joins?)
   (define/generic part-empty? change-empty?)
   (define (change-apply c v)
     (check-parts 'change-apply (side-change-parts c) (vector-length v))
     (define-values (new back)
       (for/lists (new back) ([p (in-list (side-change-parts c))] [x (in-vector v)]) (if p (part-apply p x) (values x #f))))
     (values (vector->immutable-vector (list->vector new)) (side-change back)))
   (define (change-rebase a b [back #f])
     (define-values (as bs)
       (if (alike-parts? a b)
           (for/lists (as bs) ([p (in-list (side-change-parts a))] [q (in-list (side-change-parts b))]
                               [r (in-list (if back (side-change-parts back) (side-change-parts b)))])
             (cond [(not (and p q)) (values p q)]
                   [else (define-values (p* q*) (if (and back r) (part-rebase p q r) (part-rebase p q)))
                         (values (or p* 'stuck) (or q* 'stuck))]))
           (values '(stuck) '())))
     (if (memq 'stuck as) (values #f #f) (values (side-change as) (side-change bs))))
   (define (change-compose a b [undone #f])
     (define parts
       (if (alike-parts? a b)
           (for/list ([p (in-list (side-change-parts a))] [q (in-list (side-change-parts b))]
                      [u (in-list (if undone (side-change-parts undone) (side-change-parts a)))])
             (cond [(not p) q] [(not q) p] [(or (if (and undone u) (part-compose p q u) (part-compose p q))) => values] [else 'stuck]))
           '(stuck)))
     (and (not (memq 'stuck parts)) (side-change parts)))
   (define (change-depends? c back)
     (and (alike-parts? c back)
          (for/or ([p (in-list (side-change-parts c))] [q (in-list (side-change-parts back))]) (and p q (part-depends? p q)))))
   (define (change-joins? a b)
     (and (alike-parts? a b)
          (for/and ([p (in-list (side-change-parts a))] [q (in-list (side-change-parts b))]) (or (not p) (not q) (part-joins? p q)))))
   (define (change-empty? c) (for/and ([p (in-list (side-change-parts c))]) (or (not p) (part-empty? p))))])
(define (alike-parts? a b) (and (side-change? b) (= (length (side-change-parts a)) (length (side-change-parts b)))))
(define (check-parts who parts places)
  (unless (= (length parts) places)
    (raise-arguments-error who "the change is for a vector of another length" "change" (length parts) "vector" places)))
(define (parts-change . parts)
  (unless (andmap (lambda (p) (or (not p) (change? p))) parts) (raise-argument-error 'parts-change "changes, or #f for a part that stays" parts))
  (side-change parts))
(define (parts-change? v) (side-change? v))
