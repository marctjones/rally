#lang racket/base
;; Copies that were changed apart and brought together: what each did is there, and what they disagree on is told and kept.
(require rackunit racket/list "store.rkt" "merge.rkt" "file.rkt")

(define-values (start id)
  (let* ([new #f] [s (store-change (empty-store) "New" (lambda (s) (define-values (t i) (add-thing s 'record (hasheq 'name "Pine" 'stage "New"))) (set! new i) t))])
    (values s new)))
(define (write s who field value [id id]) (store-change s (format "~a" field) (lambda (s) (set-field s id field value)) #:author who))
(define (field s name [id id]) (store-value s id name))
(define (values-in s) (for/list ([c (store-conflicts s)]) (list (conflict-field c) (sort (map version-value (conflict-versions c)) string<?))))
(define (same-there? a b) (equal? (for/list ([t (store-things a)]) (cons (thing-id t) (thing-fields t))) (for/list ([t (store-things b)]) (cons (thing-id t) (thing-fields t)))))

(test-case "different fields of one record go together"
  (define m (merge-stores (write start "Ada" 'name "Oak") (write (store-fork start) "Ben" 'stage "Done")))
  (check-equal? (list (field m 'name) (field m 'stage)) '("Oak" "Done"))
  (check-equal? (store-conflicts m) '()))
(test-case "the same field: both values stay until somebody chooses"
  (define a (write start "Ada" 'stage "Done"))
  (define b (write (write (store-fork start) "Ben" 'stage "Late") "Ben" 'stage "Lost"))
  (define m (merge-stores a b))
  (check-equal? (values-in m) '((stage ("Done" "Lost"))))
  (check-true (same-there? m (merge-stores b a)) "it is the same from both sides")
  (define c (first (store-conflicts m)))
  (for ([v (conflict-versions c)])
    (define chosen (choose-version m c v "Choose" #:author "Ada"))
    (check-equal? (field chosen 'stage) (version-value v))
    (check-equal? (store-conflicts chosen) '())
    (check-equal? (values-in (store-undo chosen)) '((stage ("Done" "Lost"))) "an undone choice is open again")
    ;; the choice travels: the other copy needs none
    (check-equal? (store-conflicts (merge-stores b chosen)) '())
    (check-equal? (field (merge-stores b chosen) 'stage) (version-value v))))
(test-case "the same value in both is no conflict"
  (check-equal? (store-conflicts (merge-stores (write start "Ada" 'stage "Done") (write (store-fork start) "Ben" 'stage "Done"))) '()))
(test-case "two who choose differently, apart, disagree again"
  (define m (merge-stores (write start "Ada" 'stage "A") (write (store-fork start) "Ben" 'stage "B")))
  (define c (first (store-conflicts m)))
  (define (choose s value) (choose-version s c (findf (lambda (v) (equal? value (version-value v))) (conflict-versions c)) "Choose"))
  (check-equal? (values-in (merge-stores (choose m "A") (choose (store-fork m) "B"))) '((stage ("A" "B")))))
(test-case "undone in one copy, changed on in the other"
  (define shared (write start "Ada" 'stage "Done"))
  (define m (merge-stores (store-undo shared) (write (store-fork shared) "Ben" 'stage "Sent")))
  (check-equal? (values-in m) '((stage ("New" "Sent")))))
(test-case "removed in one copy and changed in the other"
  (define gone (store-change start "Remove" (lambda (s) (remove-entry s id)) #:author "Ada"))
  (define m (merge-stores gone (write (store-fork start) "Ben" 'stage "Done")))
  (define c (first (store-conflicts m)))
  (check-eq? (conflict-field c) 'removed)
  (define kept (choose-version m c (second (conflict-versions c)) "Keep"))
  (check-equal? (field kept 'stage) "Done")
  (check-not-false (store-thing kept id))
  (check-equal? (store-conflicts kept) '())
  (define dropped (choose-version m c (first (conflict-versions c)) "Remove"))
  (check-false (store-thing dropped id))
  (check-equal? (store-conflicts dropped) '())
  (check-equal? (store-conflicts (merge-stores gone (store-fork start))) '() "removed, and not changed elsewhere"))
(test-case "a fact about a thing that was removed elsewhere goes, and the file can be read"
  (define gone (store-change start "Remove" (lambda (s) (remove-entry s id))))
  (define said (store-change (store-fork start) "Say" (lambda (s) (define-values (t _) (add-fact s id 'good #t)) t)))
  (define m (merge-stores gone said))
  (check-equal? (store-facts m) '())
  (check-not-exn (lambda () (jsexpr->store (store->jsexpr m)))))
(test-case "typing goes on in a new step after a meeting"
  (define (type s t) (store-change s "Type" (lambda (s) (set-field s id 'name t)) #:group 'name))
  (define a (type start "P"))
  (define b (merge-stores (store-fork start) a))
  (define a2 (type (merge-stores a b) "Pi"))
  (check-equal? (field (merge-stores b a2) 'name) "Pi"))

;; Whatever three copies do, and in whatever order they meet, they come to the same
(test-case "any order of meeting comes to the same"
  (for ([seed (in-range 60)])
    (random-seed seed)
    (define (work s who)
      (for/fold ([s s]) ([_ (in-range (random 1 6))])
        (case (random 5)
          [(0) (store-undo s #:author who)]
          [(1) (store-change s "New" (lambda (s) (define-values (t _) (add-thing s 'record (hasheq 'name who))) t) #:author who)]
          [(2) (define cs (store-conflicts s))
               (if (null? cs) s (let ([c (list-ref cs (random (length cs)))]) (choose-version s c (list-ref (conflict-versions c) (random (length (conflict-versions c)))) "Choose" #:author who)))]
          [else (define ts (store-things s 'record))
                (if (null? ts) s (write s who (list-ref '(name stage note) (random 3)) (format "~a~a" who (random 100)) (thing-id (list-ref ts (random (length ts))))))])))
    (define-values (a b c)
      (for/fold ([a start] [b (store-fork start)] [c (store-fork start)]) ([_ (in-range 3)])
        (define-values (a2 b2 c2) (values (work a "Ada") (work b "Ben") (work c "Cy")))
        (define m (merge-stores a2 b2))
        (if (zero? (random 2)) (values m (store-fork m) c2) (values a2 b2 c2))))
    (define one (merge-stores (merge-stores a b) c))
    (define two (merge-stores c (merge-stores b a)))
    (check-true (same-there? one two))
    (check-equal? (map (lambda (c) (list (conflict-id c) (conflict-field c) (sort (map (lambda (v) (format "~s" (version-value v))) (conflict-versions c)) string<?))) (store-conflicts one))
                  (map (lambda (c) (list (conflict-id c) (conflict-field c) (sort (map (lambda (v) (format "~s" (version-value v))) (conflict-versions c)) string<?))) (store-conflicts two)))
    (check-true (same-there? one (jsexpr->store (store->jsexpr one))))
    (check-equal? (new-steps one a) 0)))
