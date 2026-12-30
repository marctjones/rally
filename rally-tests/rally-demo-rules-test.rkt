#lang racket/base
;; Fieldbook's rules in plain words: what follows from them, why, and what would make it so. Without a window.
(require rackunit racket/list racket/string "../rally/work.rkt" "../rally-demo/old-ideas/base/things.rkt" "../rally-demo/old-ideas/base/formula.rkt"
         "../rally-demo/old-ideas/fieldbook/model.rkt" "../rally-demo/old-ideas/fieldbook/making.rkt" "../rally-demo/old-ideas/fieldbook/rules.rkt"
         "../rally-demo/old-ideas/fieldbook/reasons.rkt" "../rally-demo/old-ideas/fieldbook/book.rkt" "../rally-demo/old-ideas/fieldbook/commands.rkt" "../rally-demo/old-ideas/fieldbook/sample.rkt")

(define s (work-value (sample-fieldbook)))
(define (id t n [s s]) (record-called s (table-called s t) n))
(define (fld t n [s s]) (field-called s (table-called s t) n))
(define (is? t r f [s s]) (so? s (id t r s) (field-id (fld t f s))))
(define (which t f [s s]) (for/list ([r (in-list (table-records s (table-called s t)))] #:when (is? t (record-title s (thing-id r)) f s)) (record-title s (thing-id r))))
(define (with t name text [s s]) (define-values (s1 _) (new-field s (table-called s t) name "rule" #:formula text)) s1)
(define (put t r f words [s s]) (put-text s (id t r s) (fld t f s) words))
(define (wrong t name text) (or (rule-wrong s (table-called s t) name text) "fine"))

(test-case "words are read as a person writes them, and shown as they would be written"
  (define (again text) (rule->text s (text->rule s (table-called s "Repairs") text)))
  (check-equal? (again "if Due is before 2027-03-18 and status is not done, or if any repairs is urgent") "Due is before 2027-03-18 and Status is not \"Done\"\nor if any Repairs is Urgent")
  (check-equal? (again "its Hours is at least 3 and Customer is Dana Whitlock") "Hours is at least 3 and Customer is \"Dana Whitlock\"")
  (check-equal? (again "Town of Customer is \"Saltby and more\"") "Town of Customer is \"Saltby and more\"")
  (for ([t '("Due is before 2027-03-18" "Due is on or after 2027-03-18" "Hours is at most 3 and Due is on or before 2027-03-18" "Hours is over 3" "Paid" "not Paid" "Notes is empty" "Customer is not a Pays first" "every Repairs is not Paid" "count of Repairs is over 1" "(Hours > 1 or Paid) and Due > Received")])
    (define once (again t))
    (check-equal? (again once) once t)))
(test-case "a rule that goes on from record to record"
  (check-equal? (which "Repairs" "Urgent") '("Crack in the top" "No sound from the bridge pickup" "New pegs" "Lower the strings")))
(test-case "a rule still holds after its fields and tables got other names"
  (define s1 (set-field (set-field s (table-called s "Repairs") 'name "Jobs") (field-id (fld "Repairs" "Due")) 'label "Promised for"))
  (check-equal? (rule->text s1 (field-formula (fld "Jobs" "Urgent" s1))) "Promised for is before 2027-03-18 and Status is not \"Done\"\nor if any Jobs is Urgent")
  (check-equal? (length (which "Jobs" "Urgent" s1)) 4))
(test-case "any, no, every, and nobody there"
  (define s1 (with "Customers" "All done" "every Repairs is Finished" (with "Repairs" "Finished" "Status is Done")))
  (check-equal? (which "Customers" "All done" s1) '("Priya Raman"))
  (define s2 (let-values ([(s _) (add-record s1 (table-called s1 "Customers"))]) s))
  (check-equal? (which "Customers" "All done" s2) '("Priya Raman") "a customer without repairs has none that is done")
  (check-equal? (which "Customers" "Quiet" (with "Customers" "Quiet" "no Repairs is Urgent")) '("Priya Raman")))
(test-case "what holds itself up is not so"
  (define s1 (with "Repairs" "Ring" "Waits for is Ring"))
  (define s2 (put "Repairs" "New pegs" "Waits for" "No sound from the bridge pickup" s1))
  (check-equal? (which "Repairs" "Ring" s2) '()))
(test-case "a rule without an answer is refused, in words"
  (check-regexp-match #rx"its own opposite" (wrong "Repairs" "Calm" "not Calm"))
  (check-regexp-match #rx"go by each other" (wrong "Repairs" "Urgent" "not On hold"))
  (check-regexp-match #rx"nothing is called Hour\\. Repairs has: Repair, Customer" (wrong "Repairs" "Long" "Hour > 3"))
  (check-regexp-match #rx"Parts has no yes or no called Urgent" (wrong "Repairs" "X" "any Parts is Urgent"))
  (check-regexp-match #rx"say any Repairs" (wrong "Repairs" "X" "Repairs is Urgent"))
  (check-regexp-match #rx"is missing" (wrong "Repairs" "X" "Paid and"))
  (check-equal? (wrong "Repairs" "X" "Total is over 100 and not Paid") "fine"))
(test-case "why, and why not"
  (define y (why s (id "Repairs" "New pegs") (fld "Repairs" "Urgent")))
  (define (all-words r) (cons (reason-words r) (append-map all-words (reason-parts r))))
  (check-true (reason-so? y))
  (check-equal? (all-words y) '("Urgent" "any Repairs is Urgent" "Crack in the top" "any Repairs is Urgent" "No sound from the bridge pickup" "Due is before 2027-03-18" "Status is not \"Done\""))
  (define n (why s (id "Repairs" "New frets") (fld "Repairs" "Urgent")))
  (check-false (reason-so? n))
  (check-equal? (map reason-so? (reason-parts n)) '(#f #f))
  (check-equal? (reason-now (first (reason-parts (first (reason-parts n))))) "Due is 2027-03-18")
  (check-equal? (reason-now (second (reason-parts n))) "There are no Repairs"))
(test-case "what would make it so does, each way of it, and nothing in it is too much"
  (define tried 0)
  (for* ([t '("Repairs" "Customers")] [f (table-fields s (table-called s t))] #:when (equal? "rule" (field-type f)) [r (table-records s (table-called s t))])
    (define want? (not (so? s (thing-id r) (field-id f))))
    (for ([cs (remedies s (thing-id r) f want?)])
      (set! tried (add1 tried))
      (check-equal? (so? (make-changes s cs) (thing-id r) (field-id f)) want?)
      (when (> (length cs) 1)
        (for ([c cs]) (check-equal? (so? (make-changes s (remove c cs)) (thing-id r) (field-id f)) (not want?) (format "~a" (changes->words s cs)))))))
  (check-true (> tried 20))
  (check-equal? (map (lambda (cs) (changes->words s cs)) (remedies s (id "Repairs" "New frets") (fld "Repairs" "Urgent") #t)) '(("Due of New frets becomes 2027-03-17, and is 2027-03-18 now"))))
(test-case "a proposed rule tells what it says and for whom it is so, and one that is wrong comes back with the reason"
  (define (tried with) ((proposal-change (runs->proposal "A" "B" "The assistant" (list (hasheq 'command "new-field" 'with with)))) s))
  (define after (tried (hasheq 'table "Repairs" 'field "Long wait if Received is before 2027-03-04 and Status is not Done")))
  (check-equal? (effects s after) '("Repairs, Long wait: yes if Received is before 2027-03-04 and Status is not \"Done\"" "Long wait: yes for 1 of 8: New frets"))
  (check-regexp-match #rx"nothing is called Recieved" (tried (hasheq 'table "Repairs" 'field "Long wait if Recieved is before 2027-03-04"))))

;; ---- held against Racket's own Datalog, which knows no `not` -----------------------------------------

(define (datalog-answers given)
  (define-values (constant variable literal clause theory assume prove)
    (apply values (append (for/list ([n '(constant variable literal clause)]) (dynamic-require 'datalog/ast (string->symbol (format "~a" n))))
                          (for/list ([n '(make-theory assume! prove)]) (dynamic-require 'datalog/runtime n)))))
  (define th (theory))
  (define (lit name n) (literal #f name (list (constant #f n))))
  (for* ([g given] [(way i) (in-parallel (cdr g) (in-naturals))])
    ;; each condition is a thing of its own, which is so when one of those it asks for is
    (define asked (for/list ([any-of way] [j (in-naturals)]) (define name (string->symbol (format "c~a-~a-~a" (car g) i j))) (for ([x any-of]) (assume th (clause #f (lit name 0) (list (lit 'so x))))) (lit name 0)))
    (assume th (clause #f (lit 'so (car g)) asked)))
  (for/list ([g given] #:when (pair? (prove th (lit 'so (car g))))) (car g)))
(define has-datalog? (with-handlers ([exn:fail? (lambda (_) #f)]) (dynamic-require 'datalog/runtime 'make-theory) #t))
(test-case "the same follows as in Racket's Datalog, for rules made by chance"
  (when has-datalog?
    (random-seed 7)
    (for ([_ 60])
      (define n 12)
      (define given (for/list ([i n]) (cons i (for/list ([_ (random 3)]) (for/list ([_ (random 3)]) (for/list ([_ (add1 (random 2))]) (random n)))))))
      (check-equal? (sort (hash-keys (what-follows given)) <) (datalog-answers given)))))
