#lang racket/base
;; Made-up records for the demos: open source components, the products they are in, and their licenses. No name stands for a real person,
;; product or project; the licenses are real, and what is said of them is much simplified.
(require racket/contract/base racket/list "../base/store.rkt" "model.rkt" (only-in "../rules/licenses.rkt" reaches uses))
(provide (contract-out [sample-store (-> store?)]
                       [sample-apart (-> (values store? store?))]
                       [people (listof string?)])
         table-named record-named)

(define people '("Mira Lund" "Tomas Reyes"))
(define start-time 1798272000)      ; 26 December 2026, 08:00 UTC
(define (table-named s name) (for/first ([t (in-list (tables s))] #:when (equal? name (thing-field t 'name))) (thing-id t)))
(define (record-named s name) (for*/first ([t (in-list (tables s))] [r (in-list (table-records s (thing-id t)))] #:when (equal? name (record-title s (thing-id r)))) (thing-id r)))

;; what: a list of (key label type row column width lines more), each a field with its box
(define (make-table s table layout what)
  (for/fold ([s s]) ([w (in-list what)])
    (define-values (key label type row column width lines more) (apply values w))
    (define-values (s1 id) (add-field s table label type #:key key #:choices (if (list? more) more '()) #:to (and (string? more) more)))
    (define-values (s2 _) (add-part s1 layout id row column #:width width #:lines lines))
    s2))
(define (fill s table keys rows)
  (for/fold ([s s] [ids (hash)]) ([row (in-list rows)])
    (define-values (s2 id) (add-record s table (for/hasheq ([k (in-list keys)] [v (in-list row)]) (values k v))))
    (values s2 (hash-set ids (car row) id))))

(define licenses
  ;; name, reach, notice, mark, clash
  '(("MIT" "Nothing" #t #f)
    ("Apache-2.0" "Nothing" #t #t)
    ("MPL-2.0" "Its files" #t #f)
    ("LGPL-2.1" "The library" #t #t)
    ("GPL-2.0-only" "The whole program" #t #t)
    ("GPL-3.0" "The whole program" #t #t)
    ("AGPL-3.0" "The whole program, also over a network" #t #t)
    ("Not known yet" "Not known" #f #f)))
(define components
  ;; name, version, product, license, use, changed, status, reviewer, notes
  '(("Pinecone" "4.2" "Field Notes" "MIT" "Linked in" #f "Cleared" "Mira Lund" "Reads the settings file.")
    ("Tallow" "1.9" "Field Notes" "Apache-2.0" "Linked in" #t "In review" "Mira Lund" "We changed how it retries.")
    ("Quarry" "0.8" "Field Notes" "GPL-2.0-only" "Linked in" #f "New" "" "Search in long notes. Is there another library for this?")
    ("Kiln" "12.1" "Field Notes" "GPL-3.0" "Only builds it" #f "Cleared" "Tomas Reyes" "The compiler. Nothing of it is in what we hand out.")
    ("Harbor" "6.0" "Route Planner" "AGPL-3.0" "Linked in" #f "In review" "Tomas Reyes" "Keeps the routes.")
    ("Mosaic" "2.3" "Route Planner" "MPL-2.0" "Linked in" #t "Cleared" "Tomas Reyes" "Draws the map. One file is changed.")
    ("Lantern" "3.1" "Shop Ledger" "LGPL-2.1" "Linked in" #f "In review" "Mira Lund" "The buttons and tables.")
    ("Mosaic for Ledger" "2.3" "Shop Ledger" "MPL-2.0" "Linked in" #f "New" "" "Draws the charts.")
    ("Driftwood" "0.3" "Shop Ledger" "Not known yet" "Runs beside it" #f "New" "" "Came with an old release. No license file in it.")))

(define (sample-store)
  (parameterize ([current-clock (lambda () start-time)])
    (store-change (empty-store) "Begin the register" #:author (first people)
      (lambda (s)
        (define-values (s1 parts-table parts-form) (add-table s "Components"))
        (define-values (s2 products-table products-form) (add-table s1 "Products"))
        (define-values (s3 licenses-table licenses-form) (add-table s2 "Licenses"))
        (define s4
          (make-table s3 parts-table parts-form
            `((name "Name" "text" 0 0 8 1 #f) (version "Version" "text" 0 8 4 1 #f)
              (product "Product" "link" 1 0 6 1 ,products-table) (license "License" "link" 1 6 6 1 ,licenses-table)
              (use "How it is used" "choice" 2 0 6 1 ,uses) (changed "We changed it" "yes-no" 2 6 6 1 #f)
              (status "Status" "choice" 3 0 6 1 ("New" "In review" "Cleared" "Replace")) (reviewer "Reviewer" "text" 3 6 6 1 #f)
              (notes "Notes" "long" 4 0 12 2 #f))))
        (define s5
          (make-table s4 products-table products-form
            `((name "Name" "text" 0 0 8 1 #f) (release "Release" "text" 0 8 4 1 #f)
              (handed-out "Copies are given to others" "yes-no" 1 0 12 1 #f) (served "Others use it over a network" "yes-no" 2 0 12 1 #f)
              (contact "Contact" "text" 3 0 12 1 #f))))
        (define s6
          (make-table s5 licenses-table licenses-form
            `((name "Name" "text" 0 0 12 1 #f) (reach "Its source terms reach" "choice" 1 0 12 1 ,reaches)
              (notice "Its text and notices go along" "yes-no" 2 0 12 1 #f) (mark "Changes have to be marked" "yes-no" 3 0 12 1 #f)
              (clash-with "Does not go together with" "link" 4 0 12 1 ,licenses-table))))
        (define-values (s7 product-ids) (fill s6 products-table '(name release handed-out served contact)
                                              '(("Field Notes" "2.0" #t #f "Mira Lund") ("Route Planner" "1.4" #f #t "Tomas Reyes") ("Shop Ledger" "5.1" #t #f "Mira Lund"))))
        (define-values (s8 license-ids) (fill s7 licenses-table '(name reach notice mark) licenses))
        (define s9 (set-field s8 (hash-ref license-ids "GPL-2.0-only") 'clash-with (hash-ref license-ids "Apache-2.0")))
        (define-values (s10 _) (fill s9 parts-table '(name version product license use changed status reviewer notes)
                                     (for/list ([c (in-list components)])
                                       (list* (first c) (second c) (hash-ref product-ids (third c)) (hash-ref license-ids (fourth c)) (cddddr c)))))
        s10))))

;; Two copies of it, after a day in which the office and a laptop on a train did not see each other
(define (sample-apart)
  (define office (sample-store))
  (define laptop (store-fork office))
  (define-values (mira tomas) (values (first people) (second people)))
  (define (work s who hour . steps)
    (for/fold ([s s]) ([x (in-list steps)] [i (in-naturals)])
      (parameterize ([current-clock (lambda () (+ start-time 86400 (* 3600 hour) (* i 420)))]) (store-change s (car x) (cdr x) #:author who))))
  (define ((put name field value) s) (set-field s (record-named s name) field value))
  (values
   (work office mira 2
         (cons "Edit Status" (put "Harbor" 'status "Cleared"))
         (cons "Edit Notes" (put "Lantern" 'notes "The buttons and tables. Loaded as a separate file, so it can be exchanged."))
         (cons "Edit Reviewer" (put "Quarry" 'reviewer mira))
         (cons "Delete Driftwood" (lambda (s) (remove-entry s (record-named s "Driftwood")))))
   (work laptop tomas 3
         (cons "Edit We changed it" (put "Harbor" 'changed #t))
         (cons "Edit Status" (put "Harbor" 'status "Replace"))
         (cons "Edit Status" (put "Quarry" 'status "In review"))
         (cons "Edit Notes" (put "Driftwood" 'notes "Found its author: they will send us the license."))
         (cons "New Record" (lambda (s)
                              (define-values (s2 _) (add-record s (table-named s "Components")
                                                                (hasheq 'name "Sparrow" 'version "1.0" 'product (record-named s "Route Planner") 'license (record-named s "MIT")
                                                                        'use "Linked in" 'changed #f 'status "New" 'reviewer tomas 'notes "Sends the messages.")))
                              s2)))))
