#lang racket/base
;; Cards with blanks, without a window: what they find, and that Racket's datalog finds the same
(require rackunit racket/list racket/set "../rally/work.rkt" "../rally-demo/old-ideas/base/things.rkt" "../rally-demo/old-ideas/cardstock/model.rkt" "../rally-demo/old-ideas/cardstock/asking.rkt" "../rally-demo/old-ideas/cardstock/sample.rkt")
(define today "2027-01-04")
(define shop (sample-shop today))
(define (sort-id s name) (thing-id (find-sort s name)))
(define (fid s sort name) (thing-id (find-field s (sort-id s sort) name)))
;; ("Repair" ("Status" "Waiting") ...) for each card, and #:none before one that isn't there. Links are made as ask-for makes them.
(define (asked s . cards)
  (for/fold ([q no-question]) ([c (in-list cards)])
    (define none? (eq? '#:none (first c)))
    (define words (if none? (cdr c) c))
    (define q1 (ask-for s q (sort-id s (first words))))
    (define id (wanted-id (last (question-cards q1))))
    (set-none (for/fold ([q q1]) ([g (in-list (cdr words))]) (write-given q id (fid s (first words) (first g)) (second g))) id none?)))
(define (titles s q) (define f (find-answers s q today)) (check-false (found-fault f)) (for/list ([r (in-list (found-rows f))]) (for/list ([w (in-list (question-cards q))] #:unless (wanted-none? w)) (card-title s (hash-ref r (wanted-id w))))))
(define (fault s q) (found-fault (find-answers s q today)))

(test-case "whatever is filled in, the rest is found"
  (check-equal? (titles shop (asked shop '("Repair" ("Status" "waiting")))) '(("Rocking chair") ("Picture frame") ("Bookcase")))
  (check-equal? (titles shop (asked shop '("Repair" ("Item" "chair")))) '(("Rocking chair")))
  (check-equal? (titles shop (asked shop '("Repair" ("Promised" "< today") ("Status" "not Done")))) '(("Drawer front") ("Bookcase")))
  (check-equal? (titles shop (asked shop '("Repair" ("Promised" "<= today + 3") ("Hours" "> 2")))) '(("Rocking chair") ("Oak table") ("Bookcase")))
  (check-equal? (length (titles shop (asked shop '("Repair")))) 5))

(test-case "one blank on two cards joins them, from either side"
  (define q (asked shop '("Repair") '("Customer")))
  (check-equal? (length (question-links q)) 1)                     ; found by what stands in both
  (check-equal? (length (titles shop q)) 5)
  (check-equal? (titles shop (asked shop '("Repair") '("Customer" ("Name" "Ines")))) '(("Rocking chair" "Ines Moreau") ("Oak table" "Ines Moreau")))
  (check-equal? (titles shop (asked shop '("Repair" ("Item" "Bookcase")) '("Customer"))) '(("Bookcase" "Tomas Reed")))
  (check-equal? (titles shop (asked shop '("Customer" ("Town" "Oakport")) '("Repair" ("Status" "waiting")))) '(("Bea Lindqvist" "Picture frame")))
  (check-equal? (question-words shop (asked shop '("Repair" ("Status" "waiting")) '("Customer"))) "Each Repair where Status is waiting, with each Customer where Name is the Customer of the Repair."))

(test-case "what is not there can be asked for"
  (check-equal? (titles shop (asked shop '("Customer") '(#:none "Repair"))) '(("Omar Haddad")))
  (check-equal? (titles shop (asked shop '("Customer") '(#:none "Repair" ("Status" "waiting")))) '(("Omar Haddad")))
  (check-equal? (titles shop (asked shop '("Customer") '(#:none "Repair" ("Status" "done")))) '(("Tomas Reed") ("Bea Lindqvist") ("Omar Haddad")))
  (check-regexp-match "has to be there" (fault shop (asked shop '(#:none "Repair")))))

(test-case "two question cards of one kind are two cards, and nothing equals an empty field"
  (define q0 (asked shop '("Repair" ("Item" "chair")) '("Repair")))
  (check-equal? (length (titles shop q0)) 4)
  (define customer (fid shop "Repair" "Customer"))
  (define q (link-place q0 (cons 2 customer) (cons 1 customer)))
  (check-equal? (titles shop q) '(("Rocking chair" "Oak table")))
  (define-values (s card) (add-card shop (sort-id shop "Repair")))
  (define-values (s1 other) (add-card s (sort-id shop "Repair")))
  (check-equal? (length (titles s1 (link-place (asked s1 '("Repair" ("Item" "empty")) '("Repair")) (cons 2 customer) (cons 1 customer)))) 0)
  (check-equal? (length (titles s1 (asked s1 '("Repair" ("Item" "empty"))))) 2)
  (check-equal? (length (titles s1 (asked s1 '("Repair" ("Item" "not empty"))))) 5)
  ;; the same blank is not said twice, and one can be taken away
  (check-equal? (length (question-links (link-place q (cons 1 customer) (cons 2 customer)))) 1)
  (check-equal? (question-links (link-place q (cons 2 customer) #f)) '()))

(test-case "what is worked out can be asked for too"
  (define s (sample-stack today))
  (check-equal? (titles s (asked s '("Cut" ("Square metres" "> 0.5")))) '(("Table top")))
  (check-equal? (length (titles s (asked s '("Cut" ("Sawn" "no"))))) 3)
  (check-equal? (titles s (asked s '("Cut" ("Notes" "knots")))) '(("Leg"))))

(test-case "what can't be asked is told in words"
  (define (told . g) (fault shop (asked shop (cons "Repair" (list g)))))
  (check-regexp-match "^Hours: Nothing here is called many" (told "Hours" "many"))
  (check-regexp-match "^Promised: A day" (told "Promised" "7"))
  (check-regexp-match "more or less" (told "Item" "> chair"))
  (check-regexp-match "missing" (told "Hours" ">"))
  (check-regexp-match "can't share" (let ([q (asked shop '("Customer") '(#:none "Repair") '(#:none "Repair"))]) (fault shop (link-place q (cons 3 (fid shop "Repair" "Item")) (cons 2 (fid shop "Repair" "Item")))))))

(test-case "a question is kept with the stack, and loses only what was deleted"
  (define q (asked shop '("Repair" ("Status" "waiting")) '("Customer")))
  (define s (keep-question shop "Who waits" q))
  (check-false (stack-fault s))
  (define path-of (jsexpr->work (work->jsexpr (work s #:check stack-fault)) #:check stack-fault))
  (check-equal? (thing->question (work-value path-of) (first (kept-questions (work-value path-of)))) q)
  (check-equal? (length (kept-questions (keep-question s "who waits" no-question))) 1)
  (define gone (remove-sort s (sort-id s "Customer")))
  (check-equal? (length (question-cards (thing->question gone (first (kept-questions gone))))) 1)
  (check-not-false (stack-fault (set-field s (thing-id (first (kept-questions s))) 'cards '((1 2 3))))))

;; ---- datalog says the same ----
(define (question-without-links q) (question (question-cards q) '()))
(define (invented n customers)
  (define (pick l) (list-ref l (random (length l))))
  (define-values (s0 c) (add-kind (new-stack) "Customer"))
  (define-values (s1 r) (add-kind s0 "Repair"))
  (define (fields s sort names) (for/fold ([s s]) ([n names]) (define-values (s* _) (add-field s sort n "text")) s*))
  (define s2 (fields (fields s1 c '("Name" "Town")) r '("Item" "Customer" "Status")))
  (define (row s sort . vs) (define-values (s* id) (add-card s sort)) (for/fold ([s s*]) ([f (fields-of s* sort)] [v vs]) (set-value s id f v)))
  (define s3 (for/fold ([s s2]) ([i customers]) (row s c (format "c~a" i) (pick '("north" "south" "")))))
  (for/fold ([s s3]) ([i n]) (row s r (format "i~a" i) (pick (cons "" (for/list ([i (+ 2 customers)]) (format "c~a" i)))) (pick '("waiting" "done")))))
;; It comes with Racket, but Rally doesn't depend on it, so this asks for it only where it is
(define datalog? (collection-path "datalog" #:fail (lambda (_) #f)))
(define (by-datalog statements)
  (parameterize ([current-namespace (make-base-namespace)])
    (namespace-require 'datalog)
    (eval `(let ([t (make-theory)]) ,@(map (lambda (l) `(datalog t ,l)) statements) (for/list ([h (datalog t (? (both R C)))]) (cons (hash-ref h 'R) (hash-ref h 'C)))))))
(test-case "Racket's datalog finds the same cards"
  (for ([round (if datalog? 5 0)])
    (define s (invented 30 8))
    (define (all sort) (for/list ([c (cards-of s (sort-id s sort))]) (cons (thing-id c) (map (lambda (f) (stored c f)) (fields-of s (sort-id s sort))))))
    (define theirs
      (list->set
       (by-datalog `(,@(for/list ([c (all "Customer")]) `(! (customer . ,c)))
                     ,@(for/list ([c (all "Repair")] #:unless (equal? "" (third c))) `(! (repair . ,c)))
                     (! (:- (both R C) (customer C N "north") (repair R I N "waiting")))))))
    (define customer-name (fid s "Customer" "Name"))
    (define q (link-place (question-without-links (asked s '("Repair" ("Status" "waiting")) '("Customer" ("Town" "north")))) (cons 2 customer-name) (cons 1 (fid s "Repair" "Customer"))))
    (define ours (for/set ([r (found-rows (find-answers s q today))]) (cons (hash-ref r 1) (hash-ref r 2))))
    (check-equal? ours theirs)))

(test-case "many cards are asked soon enough, and too many answers are cut and said so"
  (define s (invented 3000 300))
  (define name (fid s "Customer" "Name"))
  (define q (link-place (question-without-links (asked s '("Repair" ("Status" "waiting")) '("Customer" ("Town" "north")))) (cons 2 name) (cons 1 (fid s "Repair" "Customer"))))
  (define-values (r _ ms __) (time-apply find-answers (list s q today)))
  (printf "3,000 cards joined with 300 in ~a ms, ~a answers\n" ms (length (found-rows (first r))))
  (check-true (found-more? (find-answers s (asked s '("Repair")) today))))
