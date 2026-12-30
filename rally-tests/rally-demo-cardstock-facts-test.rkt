#lang racket/base
;; Facts read from loose slips: what is refused before a person sees it, and what is accepted
(require rackunit racket/list racket/string "temp.rkt" "../rally-demo/old-ideas/base/things.rkt" "../rally-demo/old-ideas/cardstock/model.rkt" "../rally-demo/old-ideas/cardstock/facts.rkt" "../rally-demo/old-ideas/cardstock/helper.rkt"
         (only-in "../rally-demo/old-ideas/cardstock/piles.rkt" slips) (only-in "../rally-demo/old-ideas/cardstock/sample.rkt" sample-shop))
(define s (sample-shop "2027-03-10"))
(define (field s kind name) (thing-id (findf (lambda (f) (equal? name (name-of f))) (fields-of s (thing-id (findf (lambda (k) (equal? kind (name-of k))) (sorts s)))))))
(define (slip-with s words) (thing-id (findf (lambda (t) (string-contains? (thing-field t 'text) words)) (slips s))))
(define loose (slip-with s "wobbles"))
(define (try s name value words #:slip [slip loose] #:kind [kind "Repair"]) (propose-fact s slip (field s kind name) value words #:author "Model"))

(test-case "what can't be from the slip is refused"
  (check-regexp-match "not on the slip" (try s "Hours" "3" "3 hours"))
  (check-regexp-match "needs the words" (try s "Hours" "3" " "))
  (check-regexp-match "text has to stand" (try s "Item" "Walnut bookcase" "The bookcase"))
  (check-regexp-match "text has to stand" (try s "Customer" "Ines Moreau" "Tomas rang"))
  (check-regexp-match "takes" (try s "Promised" "Friday" "Friday"))
  (check-regexp-match "one of: Waiting" (try s "Status" "Standing" "waiting"))
  (check-regexp-match "no such slip" (try s "Hours" "3" "Three hours" #:slip (thing-id (first (sorts s)))))
  (check-regexp-match "needs a value" (try s "Item" "" "bookcase")))

(test-case "a short name stands for the only one it can mean"
  (define (value s) (thing-field (last (waiting-facts s)) 'value))
  (check-equal? (value (try s "Customer" "Tomas Reed" "Tomas rang")) "Tomas Reed")
  (check-equal? (value (try s "Customer" "Tomas" "Tomas rang")) "Tomas Reed")
  (check-equal? (value (try s "Item" "bookcase" "The bookcase")) "bookcase")
  (define-values (two c) (add-card s (thing-id (first (sorts s)))))
  (define s2 (set-value two c (find-field two c "Name") "Tomas Hale"))
  (check-regexp-match "one name" (try s2 "Customer" "Tomas Reed" "Tomas"))
  (check-equal? (value (try s2 "Customer" "Tomas" "Tomas")) "Tomas"))

(test-case "accepted facts of a slip stand on one card, with the words that they came from"
  (define a (try (try (try s "Item" "bookcase" "The bookcase") "Hours" "3" "Three hours") "Promised" "2027-03-12" "Friday"))
  (check-equal? (length (waiting-facts a loose)) 3)
  (check-equal? (length (fact-marks a loose)) 3)
  (check-regexp-match "there already" (try a "Hours" "4" "Three hours"))
  (check-regexp-match "a Friday" (fact-note a (last (waiting-facts a))))
  (check-false (fact-note a (first (waiting-facts a))))
  (define before (length (cards-of a (thing-field (store-thing a (field a "Repair" "Item")) 'on))))
  (define b (for/fold ([s a]) ([t (in-list (waiting-facts a))]) (accept-fact s (thing-id t))))
  (define repairs (cards-of b (thing-field (store-thing b (field b "Repair" "Item")) 'on)))
  (check-equal? (length repairs) (add1 before))
  (define new (thing-id (last repairs)))
  (check-equal? (map (lambda (n) (stored (store-thing b new) (store-thing b (field b "Repair" n)))) '("Item" "Hours" "Promised")) '("bookcase" 3 "2027-03-12"))
  (check-equal? (length (card-sources b new)) 3)
  (check-equal? (waiting-facts b) '())
  (check-false (stack-fault b)))

(test-case "a fact that was refused doesn't come again, and one without its slip is gone"
  (define a (try s "Hours" "3" "Three hours"))
  (define r (refuse-fact a (thing-id (first (waiting-facts a)))))
  (check-regexp-match "refused this" (try r "Hours" "3" "Three hours"))
  (check-pred things? (try r "Hours" "2" "Three hours"))
  (check-equal? (waiting-facts (remove-thing a loose)) '()))

(test-case "an assistant sees the slips that it was given, and the helper reads labels"
  (define labels (slip-with s "Kitchen"))
  (check-equal? (map (lambda (j) (hash-ref j 'id)) (slips->jsexpr s (list labels))) (list labels))
  (define said (fact-ideas (hash-set (stack->jsexpr s "") 'slips (slips->jsexpr s (list labels loose)))))
  (check-equal? (map (lambda (h) (hash-ref h 'value)) said) '("Kitchen stool" "Bea Lindqvist" "2027-03-19")))
