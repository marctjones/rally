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
;; sets: path -> what is set there, or `none` where the key is taken out. No path begins with another.
(struct paths-change (sets)
  #:transparent
  #:methods gen:change
  [(define (change-apply c v)
     (for/fold ([v* v] [back (hash)] #:result (values v* (paths-change back))) ([(path new) (in-hash (paths-change-sets c))])
       (define old (path-ref v path))
       (values (path-put v* path new) (if (equal? old new) back (hash-set back path old)))))
   (define (change-rebase a b [back #f])
     (if (paths-change? b)
         (let ([as (paths-change-sets a)] [bs (paths-change-sets b)])
           (values (paths-change (earlier-sets as bs)) (paths-change (later-sets bs as))))
         (values #f #f)))
   (define (change-compose a b [undone #f])
     (and (paths-change? b) (paths-change (for/fold ([sets (paths-change-sets a)]) ([(path new) (in-hash (paths-change-sets b))]) (put-set sets path new)))))
   (define (change-depends? c back)
     (and (paths-change? back)
          (for*/or ([p (in-hash-keys (paths-change-sets c))] [q (in-hash-keys (paths-change-sets back))]) (or (begins? p q) (begins? q p)))))
   (define (change-empty? c) (hash-empty? (paths-change-sets c)))])
(define (keyed-change? v) (paths-change? v))

(define (begins? path start) (or (null? start) (and (pair? path) (equal? (car path) (car start)) (begins? (cdr path) (cdr start)))))

(define (path-ref v path)
  (let loop ([at v] [left path])
    (cond [(not (hash? at)) (raise-arguments-error 'change-apply "there is no hash to change at that path" "path" path "value" v)]
          [(null? (cdr left)) (hash-ref at (car left) none)]
          [else (loop (hash-ref at (car left) #f) (cdr left))])))
;; v with new at path, where path-ref has found its hash
(define (path-put v path new)
  (cond [(pair? (cdr path)) (hash-set v (car path) (path-put (hash-ref v (car path)) (cdr path) new))]
        [(absent? new) (hash-remove v (car path))]
        [else (hash-set v (car path) new)]))
(define (inside? v path)      ; whether v has a hash for the last key of path
  (and (hash? v) (or (null? (cdr path)) (inside? (hash-ref v (car path) #f) (cdr path)))))

;; sets, and then new at path.
(define (put-set sets path new)
  (define around (for/first ([p (in-hash-keys sets)] #:when (and (begins? path p) (not (equal? p path)))) p))
  (cond
    [(not around) (hash-set (for/hash ([(p v) (in-hash sets)] #:unless (begins? p path)) (values p v)) path new)]
    [else
     (define-values (at rest) (values (hash-ref sets around) (list-tail path (length around))))
     (unless (inside? at rest) (raise-arguments-error 'change-compose "the first change leaves no hash at that path" "path" path))
     (hash-set sets around (path-put at rest new))]))

;; Of two changes of one value, the earlier's sets as they are after the later's: what these set again is gone, and what
;; they set inside a hash that it sets whole is taken in.
(define (earlier-sets sets later)
  (for*/hash ([(path new) (in-hash sets)] #:unless (for/or ([q (in-hash-keys later)]) (begins? path q)))
    (values path
            (for/fold ([new new]) ([(q o) (in-hash later)] #:when (begins? q path))
              (define rest (list-tail q (length path)))
              (if (inside? new rest) (path-put new rest o) new)))))
;; And the later's after the earlier's: all stand, but for one inside what that left without its hash.
(define (later-sets sets earlier)
  (for*/hash ([(path new) (in-hash sets)]
              #:unless (for/or ([(q o) (in-hash earlier)])
                         (and (begins? path q) (not (equal? path q)) (not (inside? o (list-tail path (length q)))))))
    (values path new)))

;; edits: what keyed-set and keyed-remove make.
(define (keyed-change . edits)
  (unless (andmap paths-change? edits) (raise-argument-error 'keyed-change "keyed changes" edits))
  (for/fold ([c (paths-change (hash))]) ([e (in-list edits)]) (change-compose c e)))
(module+ for-work (provide keyed-change-of-many keyed-change-paths))
;; For Rally's Work: sets, a list of (cons path value), and gone, a list of paths, of which none begins with another. So nothing has to be looked through.
(define (keyed-change-of-many sets gone)
  (paths-change (for/fold ([h (make-immutable-hash sets)]) ([p (in-list gone)]) (hash-set h p none))))
(define (keyed-change-paths c) (hash-keys (paths-change-sets c)))
(define (check-path who path) (unless (and (pair? path) (list? path)) (raise-argument-error who "a non-empty list of keys" path)))
(define (keyed-set path value) (check-path 'keyed-set path) (paths-change (hash path value)))
(define (keyed-remove path) (check-path 'keyed-remove path) (paths-change (hash path none)))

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
