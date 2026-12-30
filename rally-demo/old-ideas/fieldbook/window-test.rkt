#lang racket/base
;; The window of a fieldbook, without a screen: what a person presses and types, and what comes of it.
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/list racket/string (except-in "../../../rally/main.rkt" step-number) (except-in "../../../rally/test.rkt" state/c)
         "../base/store.rkt" "../records/model.rkt" "../records/desk.rkt" "sample.rkt" "making.rkt" "changes.rkt" "noticing.rkt" "book.rkt" "fieldbook.rkt")

(define (open)
  (define b (make-book (sample-fieldbook) #:author "Ines Hollis" #:by "Status"))
  (define h (make-headless (book-view b (book-actions b)) #:width 1360 #:height 860 #:theme (rally-theme #:scheme 'light)))
  (go b "Repairs" "New frets")
  (headless-frame! h)
  (values b (book-desk b) h))
(define (go b table name) (define s (desk-now (book-desk b))) (go-to! (book-desk b) (record-called s (table-called s table) name)))
(define (type! h name words #:enter? [enter? #t])
  (root-focus! (headless-root h) (handle-element (find h #:role 'text-input #:name name)))
  (for ([c words]) (headless-key! h c))
  (when enter? (headless-key! h 'enter))
  (headless-frame! h))
(define (value b table record label) (define s (desk-now (book-desk b))) (define t (table-called s table)) (record-text s (store-thing s (record-called s t record)) (field-called s t label)))
(define (press! h name) (click! (find h #:role 'button #:name name)) (headless-frame! h))
(define (shown? h rx) (pair? (find-all h #:name rx)))

(test-case "a typed name and formula make a field, and its result is there at once"
  (define-values (b d h) (open))
  (type! h "New field" "Deposit = Total / 2")
  (check-equal? (value b "Repairs" "New frets" "Deposit") "138.325")
  (check-equal? (signal-peek (book-panel b)) 'field)
  (check-true (shown? h #rx"^How it came about$"))
  (undo! d)
  (check-false (field-called (desk-now d) (table-called (desk-now d) "Repairs") "Deposit")))

(test-case "a formula that names nothing says so and leaves the file as it was"
  (define-values (b d h) (open))
  (define before (desk-now d))
  (type! h "New field" "Deposit = Total /")
  (check-eq? (desk-now d) before))

(test-case "a press on a field's name shows what it is, and a drag moves it"
  (define-values (b d h) (open))
  (press! h #rx"^Total: what this field is")
  (check-equal? (field-label (signal-peek (chosen-field b))) "Total")
  (define (row-of label) (part-row (findf (lambda (p) (equal? label (field-label (part-field p)))) (signal-peek (desk-parts d)))))
  (define before (row-of "Paid"))
  (drag! (find h #:role 'button #:name #rx"^Paid: what") (find h #:role 'button #:name #rx"^Instrument: what"))
  (headless-frame! h)
  (check-not-equal? (row-of "Paid") before))

(test-case "a new name in a field that leads elsewhere becomes a record there"
  (define-values (b d h) (open))
  (define t (table-called (desk-now d) "Customers"))
  (define n (length (table-records (desk-now d) t)))
  (lead-to! b (signal-peek (desk-record d)) (field-called (desk-now d) (table-called (desk-now d) "Repairs") "Customer") "Juno Falk")
  (headless-frame! h)
  (check-equal? (length (table-records (desk-now d) t)) (add1 n))
  (check-equal? (value b "Repairs" "New frets" "Customer") "Juno Falk")
  (check-true (shown? h #rx"Juno Falk is new in Customers")))

(test-case "a part is added from the repair that it belongs to"
  (define-values (b d h) (open))
  (type! h "New in Parts" "Side dots")
  (check-equal? (value b "Parts" "Side dots" "Repair") "New frets"))

(test-case "the past is only looked at, and a record can be brought back from it"
  (define-values (b d h) (open))
  (define before (desk-now d))
  (look-back! b (last (store-steps before)))
  (headless-frame! h)
  (check-true (shown? h #rx"The whole file as it was on"))
  (check-equal? (find-all h #:role 'text-input #:name "New field") '())
  (check-eq? (desk-now d) before)
  (press! h "Bring This Record Back")
  (check-equal? (value b "Repairs" "New frets" "Hours") "3.5")
  (check-false (signal-peek (book-then b)))
  (undo! d)
  (check-equal? (value b "Repairs" "New frets" "Hours") "5.25"))

(test-case "a proposal is done on yes alone, and undone in one step"
  (define-values (b d h) (open))
  (define x (first (notice (desk-now d))))
  (check-equal? (propose! b (suggestion-title x) (suggestion-why x) (suggestion-changes x) "The assistant") "The person will be asked.")
  (signal-set! (book-panel b) 'proposed)
  (headless-frame! h)
  (check-equal? (value b "Repairs" "Crack in the top" "Maker") "Marlow")
  (press! h #rx"^Do it: Write Marlow")
  (check-equal? (value b "Repairs" "Crack in the top" "Maker") "Marlowe")
  (check-equal? (signal-peek (book-proposed b)) '())
  (undo! d)
  (check-equal? (value b "Repairs" "Crack in the top" "Maker") "Marlow"))

(test-case "rows are shown with what they would do, and taken in on yes"
  (define-values (b d h) (open))
  (define before (desk-now d))
  (take-in-rows! b "Sample rows" sample-rows)
  (headless-frame! h)
  (check-true (shown? h #rx"Customers: 2 new records"))
  (check-eq? (desk-now d) before)
  (press! h "Take Them In")
  (check-equal? (value b "Repairs" "New bow hair" "Customer") "Magnus Teller")
  (check-true (string? (value b "Repairs" "Worn tuners" "Colour"))))

(test-case "a field of names becomes a table"
  (define-values (b d h) (open))
  (go b "Parts" "Hide glue")
  (headless-frame! h)
  (press! h #rx"^Supplier: what this field is")
  (press! h "Make It a Table of Its Own")
  (check-true (string? (table-called (desk-now d) "Suppliers")))
  (check-true (shown? h #rx"^Suppliers, 3 records")))

(test-case "the assistant, another program, comes in by its door and only proposes"
  (define-values (b w) (open-fieldbook (sample-fieldbook)))
  (define d (book-desk b))
  (define before (desk-now d))
  ((hash-ref (book-actions b (lambda () w)) 'ask))
  (wait-until w (lambda () (regexp-match? #rx"^The assistant" (or (signal-peek (book-news b)) ""))) #:what "the assistant" #:timeout 60)
  (check-equal? (length (signal-peek (book-proposed b))) (length (notice before)))
  (check-eq? (desk-now d) before))
