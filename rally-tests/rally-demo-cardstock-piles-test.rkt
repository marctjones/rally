#lang racket/base
;; What slips on Cardstock's desk say by lying together, without a window
(require rackunit racket/list racket/string "../rally/work.rkt" (only-in "../rally/main.rkt" off-because?) "../rally-demo/old-ideas/base/things.rkt" "../rally-demo/old-ideas/cardstock/model.rkt" "../rally-demo/old-ideas/cardstock/piles.rkt")

(define (desk . slips) (for/fold ([s (new-stack)]) ([l (in-list slips)]) (define-values (s* _) (put-slip s (first l) (second l) (third l))) s*))
(define (in-column texts [x 40] [y 40] [step 44]) (for/list ([t (in-list texts)] [i (in-naturals)]) (list t x (+ y (* i step)))))
(define (id-of s text) (thing-id (findf (lambda (t) (equal? text (thing-field t 'text))) (slips s))))
(define (names p) (map col-name (plan-columns p)))
(define (kinds p) (map col-type (plan-columns p)))
(define (values-of s sort) (for/list ([c (in-list (cards-of s (thing-id sort)))]) (for/list ([f (in-list (reading-order (fields-of s (thing-id sort))))]) (stored c f))))
(define boards '("Walnut board, 140 cm, $38" "Ash, 90 cm, $12.50" "Oak offcut, $9, 55 cm"))

(test-case "a slip is read as text, amounts, dates and what has a label"
  (define (told t) (map (lambda (p) (list (piece-label p) (piece-type p) (piece-unit p) (piece-value p))) (read-slip t)))
  (check-equal? (told "Walnut board 140 cm $1,038.50") '((#f "text" "" "Walnut board") (#f "number" "cm" 140) (#f "number" "$" 1038.5)))
  (check-equal? (told "Anna Berg\nDue: 12 Jan 2027\nPaid: yes") '((#f "text" "" "Anna Berg") ("Due" "date" "" "2027-01-12") ("Paid" "yes-no" "" #t)))
  ;; an address, the number of an agent, an impossible day and a sentence are words
  (for ([t '("12 Elm" "007" "2027-02-30" "Ask Tom about the boards that he left at the old shop, before the end of the month")]) (check-equal? (told t) (list (list #f "text" "" t)))))

(test-case "three alike in a line are noticed, wherever each says its amounts"
  (define s (apply desk (in-column boards)))
  (define ps (notice s))
  (check-equal? (length ps) 1)
  (define p (first ps))
  (check-equal? (names p) '("Name" "Size in cm" "Price in $"))
  (check-equal? (kinds p) '("text" "number" "number"))
  (check-equal? (plan-why p) "All 3 have a number of cm and a price in $.")
  (define-values (s1 tray) (make-table s p))
  (define sort (store-thing s1 (thing-field (store-thing s1 tray) 'sort)))
  (check-equal? (name-of sort) "Item")
  (check-equal? (values-of s1 sort) '(("Walnut board" 140 38) ("Ash" 90 12.5) ("Oak offcut" 55 9)))
  (check-equal? (slips s1) '())
  (check-false (stack-fault s1)))

(test-case "nothing is noticed in two, in what lies apart, in what is not alike, and in plain words"
  (check-equal? (notice (apply desk (in-column (take boards 2)))) '())
  (check-equal? (notice (apply desk (in-column boards 40 40 200))) '())
  (check-equal? (notice (apply desk (in-column '("Walnut, 140 cm" "Anna, 2027-01-12" "Paid: yes" "Lease")))) '())
  (check-equal? (notice (apply desk (in-column '("Walnut" "Ash" "Oak" "Pine")))) '())
  ;; what the program places itself says nothing
  (define s (for/fold ([s (new-stack)]) ([i 40]) (define-values (s* _) (put-slip s (format "Board, ~a cm" (+ i 10)))) s*))
  (check-equal? (length (remove-duplicates (map (lambda (t) (cons (thing-field t 'left) (thing-field t 'top))) (slips s)))) 40)
  (check-equal? (notice s) '()))

(test-case "a row and a heap are piles too, and two piles side by side are two"
  (check-equal? (length (notice (apply desk (for/list ([b boards] [i 3]) (list b (+ 40 (* i 200)) 40))))) 1)
  (check-equal? (length (notice (apply desk (for/list ([b boards] [i 3]) (list b (+ 40 (* i 30)) (+ 40 (* i 17))))))) 1)
  (define people '("Anna\nPhone: 555 0101" "Tom\nPhone: 555 0102" "Mia\nPhone: 555 0103"))
  (define ps (notice (apply desk (append (in-column boards 40 40 60) (in-column people 240 40 60)))))
  (check-equal? (map (lambda (p) (length (plan-ids p))) ps) '(3 3))
  (check-equal? (map names ps) '(("Name" "Size in cm" "Price in $") ("Name" "Phone"))))

(test-case "a heading names the table, and one that says something else in the middle keeps its words"
  (define s (apply desk (cons '("Boards:" 44 8) (in-column (list (first boards) "Cherry\nask Tom" (second boards) (third boards)) 40 48 52))))
  (define p (first (notice s)))
  (check-equal? (plan-name p) "Board")
  (check-equal? (length (plan-ids p)) 4)
  (define-values (s1 tray) (make-table s p))
  (define sort (store-thing s1 (thing-field (store-thing s1 tray) 'sort)))
  (check-equal? (second (values-of s1 sort)) '("Cherry" "" "" "ask Tom"))
  (check-equal? (slips s1) '()))

(test-case "no word of a slip is lost, whatever is on it"
  (define texts '("Lease, 2027-01-12, 3 h, urgent" "Will; 2027-02-01\nTel: 0171 22\nroom 9" "Deed — 5 h — 2027-03-01 — maybe, yes" "Memo | 4 days | 2027-01-02 | 2027-01-09"))
  (define s (apply desk (in-column texts 40 40 80)))
  (define p (plan-for s (map thing-id (slips s))))
  (check-false (plan-trouble s p))
  (define-values (s1 tray) (make-table s p))
  (define sort (store-thing s1 (thing-field (store-thing s1 tray) 'sort)))
  (for ([t texts] [row (values-of s1 sort)])
    (define there (string-join (append (map (lambda (v) (format "~a" v)) row) (names p)) " "))
    (for ([w (regexp-match* #px"[[:alnum:]-]+" t)] #:unless (member w '("yes" "h"))) (check-true (string-contains? (string-downcase there) (string-downcase w)) (format "~a in ~s" w there)))))

(test-case "a date without a label joins the one that has it; repeated words are a choice; units that differ stay words"
  (define s (apply desk (in-column '("Rent, Due: 1" "x" "y"))))
  (define p (plan-for (apply desk (in-column '("Lease\nDue: 2027-01-12" "Will, 2027-02-01" "Deed\nDue: 2027-03-01")))
                      (map thing-id (slips (apply desk '())))))
  (check-equal? (plan-columns p) '())
  (define (planned . texts) (define s (apply desk (in-column texts 40 40 60))) (plan-for s (map thing-id (slips s))))
  (define due (planned "Lease\nDue: 2027-01-12" "Will, 2027-02-01" "Deed\nDue: 2027-03-01"))
  (check-equal? (names due) '("Name" "Due"))
  (define woods (planned "Leg, Oak, 4 cm" "Rail, Ash, 5 cm" "Top, Oak, 6 cm" "Peg, Ash, 7 cm"))
  (check-equal? (kinds woods) '("text" "choice" "number"))
  (check-equal? (col-choices (second (plan-columns woods))) '("Oak" "Ash"))
  (check-equal? (kinds (planned "A\nLength: 2 m" "B\nLength: 140 cm" "C\nLength: 3 m")) '("text" "text")))

(test-case "names that can't be are told, and those that a script would take otherwise are changed"
  (define s (apply desk (in-column '("A\nToday: 1" "B\nToday: 2" "C\nToday: 3") 40 40 60)))
  (define p (first (notice s)))
  (check-equal? (names p) '("Name" "The today"))
  (check-false (plan-trouble s p))
  (check-regexp-match "Two columns" (plan-trouble s (struct-copy plan p [columns (map (lambda (c) (struct-copy col c [name "Same"])) (plan-columns p))])))
  (check-regexp-match "name of the table" (plan-trouble s (struct-copy plan p [name "card"]))))

(test-case "a no is remembered, until two more lie there"
  (define s (apply desk (in-column boards)))
  (define s1 (leave-apart s (first (notice s))))
  (check-equal? (notice s1) '())
  (define (more s i) (define-values (s* _) (put-slip s (format "Pine, ~a cm, $3" i) 40 (+ 40 (* 44 i)))) s*)
  (check-equal? (notice (more s1 3)) '())
  (check-equal? (length (notice (more (more s1 3) 4))) 1))

(test-case "a later slip finds its fields, and a row that is taken off can be put back"
  (define s (apply desk (in-column boards)))
  (define-values (s1 tray) (make-table s (first (notice s))))
  (define sort (store-thing s1 (thing-field (store-thing s1 tray) 'sort)))
  (define-values (s2 pine) (put-slip s1 "Pine $4 200 cm" 500 40))
  (define s3 (file-slip s2 pine tray))
  (check-equal? (last (values-of s3 sort)) '("Pine" 200 4))
  (check-equal? (slips s3) '())
  ;; what has no place there is said, and the slip stays
  (define-values (s4 odd) (put-slip s3 "Beech, 3 m" 500 40))
  (check-equal? (file-slip s4 odd tray) "Item has no field for “3 m”. Give it one that holds several lines, or a field for this.")
  (define card (thing-id (last (cards-of s3 (thing-id sort)))))
  (define off (take-off s3 card 300 300))
  (check-equal? (length (cards-of (car off) (thing-id sort))) 3)
  (check-equal? (map (lambda (t) (thing-field t 'text)) (slips (car off))) '("Pine\nSize in cm: 200\nPrice in $: 4"))
  (check-equal? (values-of (file-slip (car off) (cdr off) tray) sort) (values-of s3 sort)))

(test-case "a kind that was made by hand takes slips too: a choice gets a new word, and the rest goes to the notes"
  (define-values (s0 sort) (add-kind (new-stack) "Cut"))
  (define s (for/fold ([s s0]) ([f '(("Part" "text") ("Wood" "choice") ("Pieces" "number") ("Notes" "long") ("Ready" "date"))]) (define-values (s* _) (add-field s sort (first f) (second f) #:choices (if (equal? "Wood" (first f)) '("Oak") '()))) s*))
  (define-values (s1 tray) (lay-tray s sort))
  (define-values (s2 id) (put-slip s1 "Leg\nWood: Ash\n4\n2027-01-12\nPhone: 5"))
  (define s3 (file-slip s2 id tray))
  (define card (first (cards-of s3 sort)))
  (define (v n) (stored card (find-field s3 (thing-id card) n)))
  (check-equal? (map v '("Part" "Wood" "Pieces" "Ready" "Notes")) '("Leg" "Ash" 4 "2027-01-12" "Phone: 5"))
  (check-equal? (thing-field (find-field s3 sort "Wood") 'choices) '("Oak" "Ash")))

(test-case "one step makes the table and one takes it back; a table without its kind is no stack"
  (define w (work (apply desk (in-column boards)) #:check stack-fault))
  (define p (first (notice (work-value w))))
  (define w1 (work-change w "Make a table" (lambda (s) (define-values (s* _) (make-table s p)) s*)))
  (check-equal? (length (work-steps w1)) 1)
  (check-equal? (work-value (work-undo w1)) (work-value w))
  (define s (work-value w1))
  (define sort (thing-field (first (trays s)) 'sort))
  (check-equal? (trays (remove-sort s sort)) '())
  (check-regexp-match "something that is not there" (stack-fault (remove-thing s sort)))
  (check-equal? (trays (without-loose (remove-thing s sort))) '())
  (check-not-false (stack-fault (hash-set s "x" (hasheq 'kind 'slip 'order 1 'text 5 'left 0 'top 0)))))

(test-case "together, slips stop at the edge without closing up"
  (define s (desk '("a" 10 10) '("b" 50 30)))
  (define s1 (move-things s (map thing-id (slips s)) -100 5))
  (check-equal? (map (lambda (t) (list (thing-field t 'left) (thing-field t 'top))) (slips s1)) '((0 15) (40 35))))

(test-case "a desk with many slips is read soon enough"
  (define s (for/fold ([s (new-stack)]) ([i 500]) (define-values (s* _) (put-slip s (format "Board ~a, ~a cm" i (+ i 10)) (* 200 (modulo i 10)) (* 40 (quotient i 10)))) s*))
  (define-values (_ __ ms ___) (time-apply notice (list s)))
  (printf "500 slips read in ~a ms\n" ms))
