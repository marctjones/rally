#lang racket/base
;; Records, forms, finding, categories, and each person's own undo.
(require rackunit racket/list racket/set "../base/store.rkt" "../base/merge.rkt" "../base/file.rkt" "model.rkt" "sample.rkt")
(define s (sample-store))
(define table (table-named s "Components"))
(define records (table-records s table))
(define (field-named label [s s] [table table]) (findf (lambda (f) (equal? label (field-label f))) (table-fields s table)))
(define (titles rs [s s]) (map (lambda (r) (record-title s (thing-id r))) rs))
(define (found . asked) (titles (find-records s records (for/hash ([a (in-list asked)]) (values (field-id (field-named (car a))) (cadr a))))))

(test-case "find by what is typed in the boxes"
  (check-equal? (found '("Name" "mosaic")) '("Mosaic" "Mosaic for Ledger"))
  (check-equal? (found '("Name" "mosaic") '("Status" "new")) '("Mosaic for Ledger"))
  (check-equal? (found '("License" "gpl") '("How it is used" "linked")) '("Quarry" "Harbor" "Lantern") "a link is found by its title")
  (check-equal? (found '("Reviewer" "=")) '("Quarry" "Mosaic for Ledger" "Driftwood"))
  (check-equal? (length (found '("Reviewer" "*"))) 6)
  (check-equal? (found '("We changed it" "yes")) '("Tallow" "Mosaic"))
  (check-equal? (found '("Name" "k..m")) '("Kiln" "Lantern"))
  (check-equal? (length (found)) 9))
(test-case "sizes are compared as numbers in a number's field"
  (define-values (t f) (let ([id #f]) (define t (store-change s "F" (lambda (s) (define-values (t i) (add-field s table "Files" "number")) (set! id i) t))) (values t id)))
  (define filled (for/fold ([t t]) ([r records] [n '(9 10 100)]) (store-change t "E" (lambda (t) (set-field t (thing-id r) (field-key (field-named "Files" t)) n)))))
  (check-equal? (titles (find-records filled (table-records filled table) (hash f ">9"))) '("Tallow" "Quarry"))
  (check-equal? (take (titles (sort-records filled (table-records filled table) (field-named "Files" filled))) 3) '("Pinecone" "Tallow" "Quarry")))
(test-case "categories, in the order of a list, with the empty ones last"
  (check-equal? (map car (categories s records (field-named "Status"))) '("New" "In review" "Cleared"))
  (check-equal? (map car (categories s records (field-named "Reviewer"))) '("Mira Lund" "Tomas Reyes" "No reviewer")))
(test-case "links from the other end"
  (check-equal? (for/list ([l (leading-here s (record-named s "MPL-2.0"))]) (cons (field-label (car l)) (titles (cdr l)))) '(("License" "Mosaic" "Mosaic for Ledger"))))
(test-case "what a box takes"
  (define f (field "x" (quote x) "X" "date" (quote ()) #f (quote ())))
  (check-false (text-problem f "2028-02-29"))
  (check-not-false (text-problem f "2027-02-29"))
  (check-false (text-problem f "")))

(define layout (table-layout s table))
(define (over-each-other? s)
  (define cells (for*/list ([p (layout-parts s layout)] [r (part-lines p)] [c (part-width p)]) (cons (+ r (part-row p)) (+ c (part-column p)))))
  (or (not (= (length cells) (set-count (list->set cells)))) (ormap (lambda (c) (>= (cdr c) grid-columns)) cells)))
(test-case "boxes never lie on each other, wherever they are put"
  (check-false (over-each-other? s))
  (random-seed 7)
  (for/fold ([s s] #:result (void)) ([_ 200])
    (define p (list-ref (layout-parts s layout) (random (length (layout-parts s layout)))))
    (define s2 (if (zero? (random 3)) (size-part s (part-id p) (random 14) (random 4)) (place-part s (part-id p) (random 9) (random 14))))
    (check-false (over-each-other? s2))
    s2))
(test-case "a box that is taken away and put back shows the same"
  (define p (findf (lambda (p) (equal? "Notes" (field-label (part-field p)))) (layout-parts s layout)))
  (define off (store-change s "Take off" (lambda (s) (remove-entry s (part-id p)))))
  (check-equal? (length (layout-parts off layout)) 8)
  (define on (store-change off "Put back" (lambda (s) (define-values (t _) (add-part s layout (field-id (part-field p)) (free-row s layout) 0)) t)))
  (check-equal? (length (layout-parts on layout)) 9)
  (check-equal? (record-text on (first (table-records on table)) (part-field p)) "Reads the settings file."))

(test-case "two copies, a day apart"
  (define-values (office laptop) (sample-apart))
  (define m (merge-stores office laptop))
  (define conflicts (store-conflicts m))
  (check-equal? (map (lambda (c) (list (record-title (merge-stores laptop office) (conflict-id c)) (conflict-field c))) (take conflicts 1)) '(("Harbor" status)))
  (check-equal? (map conflict-field conflicts) '(status removed))
  (check-equal? (store-value m (record-named m "Quarry") 'status) "In review")
  (check-equal? (store-value m (record-named m "Quarry") 'reviewer) "Mira Lund")
  (check-not-false (record-named m "Sparrow"))
  (check-equal? (step-label (own-undo m "Mira Lund")) "Delete Driftwood")
  (check-equal? (step-label (own-undo m "Tomas Reyes")) "New Record")
  (check-true (store-same? m (jsexpr->store (store->jsexpr m)))))
(test-case "a change of the form and a change of a record, apart, go together"
  (define changed (store-change s "Form" (lambda (s) (define-values (t id) (add-field s table "Shelf" "text")) (define-values (u _) (add-part t layout id (free-row t layout) 0)) u) #:author "A"))
  (define filled (store-change (store-fork s) "Edit" (lambda (s) (set-field s (record-named s "Kiln") 'status "Replace")) #:author "B"))
  (define m (merge-stores changed filled))
  (check-equal? (store-conflicts m) '())
  (check-equal? (length (layout-parts m layout)) 10))
