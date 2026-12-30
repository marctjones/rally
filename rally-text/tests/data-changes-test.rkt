#lang racket/base
;; The kinds of change for an application's data (data-changes.rkt; rally #205): lists, hashes by path, whole values and
;; several side by side, each by itself and in the same random orders of undo that text goes through (history-test.rkt).
(require rackunit racket/list "../main.rkt" "gen.rkt")

(define (applied c v) (let-values ([(v* _) (change-apply c v)]) v*))
(define (back-of c v) (let-values ([(_ back) (change-apply c v)]) back))

(test-case "a list change"
  (define l '(a b c d))
  (define c (list-change 4 '((0 1 (x y)) (3 3 (z)))))
  (check-equal? (applied c l) '(x y b c z d))
  (check-equal? (applied (back-of c l) (applied c l)) l)
  (check-equal? (applied (list-splice l 1 3 '()) l) '(a d))
  (check-equal? (applied (list-changes-between l '(a c b d)) l) '(a c b d))
  (check-true (change-empty? (list-changes-between l l)))
  (check-equal? (change-map-selection (list-splice l 0 0 '(n)) 2) 3)
  (check-exn #rx"another length" (lambda () (change-apply c '(a))))
  (check-exn #rx"from to items" (lambda () (list-change 4 '((0 1 "x"))))))

(test-case "a keyed change"
  (define v (hash 'a 1 'row (hash 'x 1 'y 2)))
  (define c (keyed-change (keyed-set '(a) 5) (keyed-remove '(row x)) (keyed-set '(row z) 9)))
  (check-equal? (applied c v) (hash 'a 5 'row (hash 'y 2 'z 9)))
  (check-equal? (applied (back-of c v) (applied c v)) v)
  (check-true (change-empty? (back-of (keyed-set '(a) 1) v)) "it is that already")
  (check-exn #rx"no hash" (lambda () (change-apply (keyed-set '(none x) 1) v)))
  (check-true (change-depends? (keyed-set '(row x) 3) (keyed-remove '(row))))
  (check-true (change-depends? (keyed-remove '(row)) (keyed-set '(row x) 3)))
  (check-false (change-depends? (keyed-set '(row x) 3) (keyed-set '(row y) 3))))

(test-case "a step under another's in the same place"
  (define h0 (make-history #:queues (list person-queue (undo-queue 'helper (lambda (s) (eq? s 'helper))))))
  (define (record h c v source) (values (history-record h c v #:source source) (applied c v)))
  (define-values (h1 v1) (record h0 (keyed-set '(size) 12) (hash 'size 10) 'person))
  (define-values (h2 v2) (record h1 (keyed-set '(size) 14) v1 'helper))
  (check-false (history-can-undo? h2) "what the helper set since stands, so there is nothing to take back")
  (check-equal? (undo-plan-dependents (history-undo-plan h2 v2 1)) '(2))
  (define-values (h3 c3 _3) (history-undo-at h2 v2 1 #:dependents 'with))
  (check-equal? (applied c3 v2) (hash 'size 10))
  ;; whole values say what is in the way
  (define-values (w1 x1) (record h0 (value-change 'a 'b) 'a 'person))
  (define-values (w2 x2) (record w1 (value-change 'b 'c) 'b 'helper))
  (check-equal? (history-obstacle w2) 2)
  (check-equal? (undo-plan-obstacle (history-undo-plan w2 x2 1 #:dependents 'only)) 2)
  (check-equal? (applied (undo-plan-change (history-undo-plan w2 x2 1 #:dependents 'with)) x2) 'a))

;; Counted, not timed: how often two keys are compared or hashed for twice as much may be about twice as often (rally #744).
(define looked 0)
(struct key (n)
  #:property prop:equal+hash (list (lambda (a b _) (set! looked (add1 looked)) (= (key-n a) (key-n b)))
                                   (lambda (a _) (set! looked (add1 looked)) (key-n a)) (lambda (a _) (key-n a))))
(test-case "the work for a change of many things grows with their number, and not with its square"
  (define (work-for n)
    (define keys (build-list n key))
    (define v (for/hash ([k (in-list keys)]) (values k (hash 'x 0 'y 0))))
    (define (all field new) (apply keyed-change (for/list ([k (in-list keys)]) (keyed-set (list k field) new))))
    (set! looked 0)
    (define-values (a b) (values (all 'x 1) (all 'y 2)))
    (check-false (change-depends? a b))
    (define-values (a* b*) (change-rebase a b))
    (check-equal? (applied (change-compose a b) v) (applied b* (applied a v)))
    looked)
  (check < (work-for 1600) (* 3 (work-for 800))))

;; ---- random edits -----------------------------------------------------------------------------------

(define (pick rng l) (list-ref l (random (length l) rng)))
(define (random-splice rng l i)
  (define from (random (add1 (length l)) rng))
  (define to (min (length l) (+ from (random 3 rng))))
  (list-splice l from to (for/list ([k (random 3 rng)]) (list i k))))
(define (random-key rng v i)
  (define rows (filter (lambda (k) (hash? (hash-ref v k))) (hash-keys v)))
  (case (random 5 rng)
    [(0) (keyed-set (list (pick rng '(a b c))) (random 3 rng))]
    [(1) (keyed-remove (list (pick rng '(a b r s))))]
    [(2) (keyed-set (list (pick rng '(r s))) (hash 'x i))]
    [else (if (null? rows) (keyed-set '(r) (hash)) (keyed-set (list (pick rng rows) (pick rng '(x y z))) i))]))
(define (random-table rng v i)
  (if (zero? (random 2 rng))
      (parts-change (random-splice rng (vector-ref v 0) i) #f)
      (parts-change #f (random-key rng (vector-ref v 1) i))))
(define kinds
  (list (list "list" '(a b c d e) random-splice)
        (list "keyed" (hash 'a 1 'r (hash 'x 1 'y 2)) random-key)
        (list "whole" 0 (lambda (rng v i) (value-change v i)))
        (list "parts" (vector-immutable '(a b c) (hash 'a 1 'r (hash 'x 1))) random-table)))

;; Two changes of one value come to one value in either order, and one composed is the two.
(define ((rebase-run start change-of) rng run)
  (define-values (a b) (values (change-of rng start 1) (change-of rng start 2)))
  (define-values (a* b*) (change-rebase a b))
  (check-equal? (applied (back-of a start) (applied a start)) start)
  (when a*
    (check-equal? (applied a* (applied b start)) (applied b* (applied a start)) (format "run ~a" run))
    (check-equal? (applied (change-compose a b*) start) (applied b* (applied a start)) (format "run ~a" run))))

(define ((order-run start change-of whole?) rng run)
  (define helper (undo-queue 'helper (lambda (s) (eq? s 'helper))))
  (define-values (h v)
    (for/fold ([h (make-history #:queues (list person-queue helper))] [v start]) ([i (in-range 1 9)])
      (define c (change-of rng v i))
      (values (history-record h c v #:source (pick rng '(person helper))) (applied c v))))
  (define (all-undone h v next)
    (let loop ([h h] [v v])
      (define-values (h* c _) (next h v))
      (if h* (loop h* (applied c v)) v)))
  (for ([dependents (in-list (if whole? '(with) '(with only)))])
    (check-equal? (all-undone h v (lambda (h v)
                                    (define left (history-steps h))
                                    (if (null? left) (values #f #f #f) (history-undo-at h v (pick rng left) #:dependents dependents))))
                  start (format "run ~a, ~a" run dependents)))
  ;; and there and back again
  (define-values (h1 c1 _1) (if (null? (history-steps h)) (values #f #f #f) (history-undo-at h v (pick rng (history-steps h)) #:dependents 'with #:source 'person)))
  (when h1
    (define-values (h2 c2 _2) (history-redo h1 (applied c1 v)))
    (check-equal? (if h2 (applied c2 (applied c1 v)) (applied c1 v)) v (format "run ~a, redo" run))))

(for ([k (in-list kinds)] [seed (in-naturals 10)])
  (define-values (name start change-of) (apply values k))
  (test-case (format "random changes: ~a" name)
    (run-property (string-append name ", rebase") #:runs 500 #:seed seed (rebase-run start change-of))
    (run-property (string-append name ", undone in any order") #:runs 300 #:seed seed (order-run start change-of (equal? name "whole")))))
