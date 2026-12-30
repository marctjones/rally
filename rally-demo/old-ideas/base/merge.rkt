#lang racket/base
;; Two copies of a store that were changed apart, brought together again (after Lotus Notes).
;;
;; All the steps of both are kept, and what there is now follows from them in an order that is the same wherever they meet. Each step
;; says which steps it had seen. So of two values of one field it is known whether one was put in place of the other, which settles it,
;; or whether each was given without knowing of the other. That is a conflict: the store shows one of the values, this module tells of
;; all of them, and it stays so until somebody chooses. Nothing is lost and nothing is decided by a clock.
(require racket/contract/base racket/list "store.rkt")
(provide
 (contract-out
  [merge-stores (-> store? store? store?)]
  [new-steps (-> store? store? exact-nonnegative-integer?)]
  [struct version ([value value/c] [author string?] [time exact-integer?] [step id/c])]
  [struct conflict ([id id/c] [field symbol?] [versions (listof version?)])]
  [store-conflicts (-> store? (listof conflict?))]
  [choose-version (->* (store? conflict? version? string?) (#:author string?) store?)]))

;; field: 'removed for a thing that one copy removed while the other changed it; its versions are #t and 'absent then
(struct conflict (id field versions) #:transparent)
(struct version (value author time step) #:transparent)

;; ---- bringing together --------------------------------------------------------------------------------

(define (merge-stores a b)
  (define have (for/hash ([x (in-list (store-steps a))]) (values (step-id x) #t)))
  (define all (append (store-steps a) (filter (lambda (x) (not (hash-ref have (step-id x) #f))) (store-steps b))))
  ;; a step that saw another has seen more, so it comes later. Typing doesn't go on in a step that another copy has.
  (define ordered (sort (map (lambda (x) (struct-copy step x [group #f])) all) before?))
  (without-loose-facts (store-from-steps ordered)))
(define (seen-count x) (for/sum ([n (in-hash-values (step-seen x))]) n))
(define (before? x y)
  (define a (seen-count x)) (define b (seen-count y))
  (cond [(not (= a b)) (< a b)]
        [(not (= (step-time x) (step-time y))) (< (step-time x) (step-time y))]
        [else (string<? (step-id x) (step-id y))]))
;; How many of b's steps a has not
(define (new-steps a b)
  (define have (for/hash ([x (in-list (store-steps a))]) (values (step-id x) #t)))
  (count (lambda (x) (not (hash-ref have (step-id x) #f))) (store-steps b)))
;; A fact that one copy stated of a thing which the other removed goes with the thing
(define (without-loose-facts s)
  (define loose
    (for/list ([f (in-list (store-facts s #:states '(proposed confirmed refused)))]
               #:unless (and (store-thing s (fact-subject f)) (or (not (ref? (fact-object f))) (fact-target s f))))
      (fact-id f)))
  (if (null? loose) s (store-change s "" (lambda (s) (for/fold ([s s]) ([id (in-list loose)]) (remove-entry s id))) #:author "")))

;; ---- conflicts ---------------------------------------------------------------------------------------

(define (knows? x y) (or (eq? x y) (<= (step-number y) (hash-ref (step-seen x) (step-copy y) 0))))
(define (apart? x y) (not (or (knows? x y) (knows? y x))))

(define (store-conflicts s)
  ;; the steps that wrote each field, the newest first: id -> field -> (cons step value)s
  (define writers (make-hash))
  (define steps (store-steps s))
  (for* ([x (in-list (reverse steps))] [c (in-list (step-changes x))] #:unless (eq? 'places (change-field c)))
    (hash-update! (hash-ref! writers (change-id c) make-hasheq) (change-field c) (lambda (l) (cons (cons x (change-after c)) l)) '()))
  (define by-id (for/hash ([x (in-list steps)]) (values (step-id x) x)))
  ;; each step that took another back, with the other, the newest first
  (define undoing (for*/list ([u (in-list steps)] #:when (step-undoes u) [x (in-value (hash-ref by-id (step-undoes u) #f))] #:when x) (cons u x)))
  (define first-seen (for*/fold ([h (hash)]) ([x (in-list (reverse steps))] [c (in-list (step-changes x))]) (if (hash-has-key? h (change-id c)) h (hash-set h (change-id c) (hash-count h)))))
  (for*/list ([id (in-list (sort (hash-keys writers) < #:key (lambda (id) (hash-ref first-seen id))))]
              [fields (in-value (hash-ref writers id))]
              [found (in-list (append (removed-apart id fields)
                                      (for*/list ([field (in-list (sort (hash-keys fields) symbol<?))]
                                                  [vs (in-value (versions-of (hash-ref fields field) undoing))]
                                                  #:when (pair? (rest vs))
                                                  #:unless (gone? s id field))
                                        (conflict id field vs))))])
    found))
;; What is in a removed thing needs no choice
(define (gone? s id field) (and (not (eq? field 'removed)) (eq? #t (store-value s id 'removed))))

;; The values that no step replaced knowingly, one for each value. A list of one is no conflict.
(define (versions-of written undoing)
  (cond
    [(single-line? written) (list (car written))]
    [else
     (define left (without-undone written undoing))
     (define last-ones (filter (lambda (w) (not (ormap (lambda (v) (and (not (eq? v w)) (knows? (car v) (car w)))) left))) left))
     (remove-duplicates (map as-version last-ones) #:key version-value)]))
(define (as-version w) (define x (car w)) (version (cdr w) (step-author x) (step-time x) (step-id x)))
(define (single-line? written) (for/and ([w (in-list written)] [older (in-list (rest written))]) (knows? (car w) (car older))))
;; A step and the one that took it back count for nothing, unless something was done apart from the taking back: so when a choice is
;; undone, the conflict is there again
(define (without-undone written undoing)
  (define dropped
    (for/fold ([dropped '()]) ([p (in-list undoing)])
      (define-values (u x) (values (car p) (cdr p)))
      (define others (filter (lambda (w) (not (memq (car w) (list u x)))) written))
      (cond [(or (memq u dropped) (andmap (lambda (w) (memq (car w) dropped)) others) (not (or (assq x written) (assq u written))) (ormap (lambda (w) (apart? u (car w))) others)) dropped]
            [else (list* u x dropped)])))
  (filter (lambda (w) (not (memq (car w) dropped))) written))

;; A thing that one copy removed, while the other changed a field of it without knowing
(define (removed-apart id fields)
  (define marks (hash-ref fields 'removed '()))
  (define mark (and (pair? marks) (eq? #t (cdar marks)) (caar marks)))
  (define change
    (and mark (hash-has-key? fields 'kind)
         (for*/first ([(field written) (in-hash fields)] #:unless (eq? field 'removed) [w (in-list written)] #:when (apart? mark (car w))) (car w))))
  (cond [change (list (conflict id 'removed (list (as-version (cons mark #t)) (as-version (cons change 'absent)))))]
        [else '()]))

;; A step that chooses one of the versions. To keep a thing brings back what was removed with it.
(define (choose-version s c v label #:author [author "you"])
  (define id (conflict-id c))
  (cond
    [(and (eq? 'removed (conflict-field c)) (eq? 'absent (version-value v)))
     (define mark (version-step (first (conflict-versions c))))
     (define with (for/first ([x (in-list (store-steps s))] #:when (equal? (step-id x) mark)) (map change-id (step-changes x))))
     (define facts (filter (lambda (other) (and (not (equal? other id)) (eq? #t (store-value s other 'removed)) (not (eq? 'absent (store-value s other 'subject))))) with))
     (define back (store-settle s label id 'removed 'absent #:author author))
     (for/fold ([s back]) ([other (in-list facts)]) (store-settle s label other 'removed 'absent #:author author))]
    [else (store-settle s label id (conflict-field c) (version-value v) #:author author)]))
