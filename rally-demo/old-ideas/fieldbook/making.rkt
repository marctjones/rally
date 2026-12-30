#lang racket/base
;; What a person does to a file of records besides typing in it: a field gets another kind and what was typed in it comes along, a
;; name typed in a field becomes a record of its own, a list of names becomes a table. And the past: what a field held, and the
;; whole file as it was after any step. All of it over ../records/model.rkt, without a window.
(require racket/contract/base racket/list racket/string "../base/store.rkt" "../base/formula.rkt" "../records/model.rkt")
(provide
 (contract-out
  [field-of (-> store? string? (or/c #f field?))]
  [table-name (-> store? string? string?)]
  [table-called (-> store? string? (or/c #f string?))]
  [field-called (-> store? string? string? (or/c #f field?))]
  [record-called (-> store? string? string? (or/c #f string?))]
  [title-field (-> store? string? (or/c #f field?))]
  [new-table (-> store? string? (values store? string?))]
  [new-field (->* (store? string? string? string?) (#:to (or/c #f string?) #:choices (listof string?) #:formula string? #:width exact-positive-integer?) (values store? string?))]
  [remove-field (-> store? string? store?)]
  [remove-table (-> store? string? store?)]
  [called-or-new (-> store? string? string? (values store? string?))]
  [put-text (-> store? string? field? string? store?)]
  [set-field-kind (->* (store? string? string?) ((or/c #f string?)) store?)]
  [kinds-lost (->* (store? string? string?) ((or/c #f string?)) exact-nonnegative-integer?)]
  [table-from-field (-> store? string? string? (values store? string?))]
  [read-new-field (-> string? (values string? (or/c #f string?)))]
  ;; ---- the past
  [store-after (-> store? step? store?)]
  [step-about (-> store? step? (or/c #f string?))]
  [field-past (-> store? string? field? (listof (list/c step? string?)))]))

;; ---- by name ----------------------------------------------------------------------------------------

(define (same? a b) (string-ci=? (string-trim a) (string-trim b)))
(define (field-of s id) (define t (store-thing s id)) (and t (eq? 'field (thing-kind t)) (findf (lambda (f) (equal? id (field-id f))) (table-fields s (thing-field t 'table)))))
(define (table-name s id) (let ([t (store-thing s id)]) (if t (thing-field t 'name) "a table that was removed")))
(define (table-called s name) (let ([t (findf (lambda (t) (same? name (thing-field t 'name))) (tables s))]) (and t (thing-id t))))
(define (field-called s table label) (findf (lambda (f) (same? label (field-label f))) (table-fields s table)))
(define (title-field s table) (let ([fs (table-fields s table)]) (and (pair? fs) (first fs))))
(define (record-called s table name) (for/first ([r (in-list (table-records s table))] #:when (same? name (record-title s (thing-id r)))) (thing-id r)))

;; ---- making -----------------------------------------------------------------------------------------

;; A table begins with one field, by which its records are called
(define (new-table s name)
  (define-values (s1 table layout) (add-table s name))
  (define-values (s2 f) (add-field s1 table "Name" "text"))
  (define-values (s3 _) (add-part s2 layout f 0 0 #:width 12))
  (values s3 table))
;; Beside the last box of the form when there is room, or on a line of its own
(define (new-field s table label kind #:to [to #f] #:choices [choices '()] #:formula [formula ""] #:width [wanted (if (equal? kind "long") 12 6)])
  (define layout (table-layout s table))
  (define-values (s1 f) (add-field s table label kind #:to to #:choices choices #:formula formula))
  (define row (free-row s layout))
  (define last-row (filter (lambda (p) (= (part-row p) (sub1 row))) (layout-parts s layout)))
  (define used (for/fold ([n 0]) ([p (in-list last-row)]) (max n (+ (part-column p) (part-width p)))))
  (define beside? (and (pair? last-row) (andmap (lambda (p) (= 1 (part-lines p))) last-row) (<= (+ used wanted) grid-columns)))
  (define-values (s2 _) (add-part s1 layout f (if beside? (sub1 row) row) (if beside? used 0) #:width wanted #:lines (if (equal? kind "long") 2 1)))
  (values s2 f))
(define (remove-field s id)
  (define boxes (filter (lambda (p) (equal? id (thing-field p 'field))) (store-things s 'part)))
  (for/fold ([s (remove-entry s id)]) ([p (in-list boxes)]) (remove-entry s (thing-id p))))
(define (remove-table s id)
  (define layouts (map thing-id (filter (lambda (l) (equal? id (thing-field l 'table))) (store-things s 'layout))))
  (define gone
    (for/list ([t (in-list (store-things s '(record field layout part)))] #:when (or (equal? id (thing-field t 'table)) (member (thing-field t 'layout) layouts))) (thing-id t)))
  (for/fold ([s (remove-entry s id)]) ([id (in-list gone)]) (remove-entry s id)))

;; The record of that name, which is made when there is none: a relation is made by typing a name
(define (called-or-new s table name)
  (define there (record-called s table name))
  (define f (title-field s table))
  (if (or there (not f)) (values s there) (put-title s table f (string-trim name))))
(define (put-title s table f name)
  (define-values (s1 id) (add-record s table))
  (values (put-text s1 id f name) id))
;; What a person or another program wrote for a field, in words
(define (put-text s id f words)
  (cond [(equal? "formula" (field-type f)) s]
        [(string=? "" (string-trim words)) (if (eq? 'absent (store-value s id (field-key f))) s (set-field s id (field-key f) (if (equal? "yes-no" (field-type f)) #f "")))]
        [(and (equal? "link" (field-type f)) (field-to f)) (define-values (s1 to) (called-or-new s (field-to f) words)) (set-field s1 id (field-key f) (or to ""))]
        [else (set-field s id (field-key f) (text->value s f words))]))

;; What was typed comes along: a name becomes a link to the record of that name, a link the name that it led to
(define (set-field-kind s id kind [to #f])
  (define f (field-of s id))
  (define table (record-table s id))
  (define said (for/list ([r (in-list (table-records s table))]) (cons (thing-id r) (record-text s r f))))
  (define s1 (set-field s id 'type kind))
  (define s2 (if (equal? kind "link") (set-field s1 id 'to to) s1))
  (define kept (filter (lambda (t) (not (string=? t ""))) (remove-duplicates (map cdr said))))
  (define s3 (if (and (equal? kind "choice") (null? (field-choices f))) (set-field s2 id 'choices (sort kept string-ci<?)) s2))
  (define now (field-of s3 id))
  (if (equal? kind "formula") (if (null? (field-formula f)) (set-field s3 id 'formula '("")) s3)
      (for/fold ([s s3]) ([p (in-list said)] #:unless (string=? "" (cdr p))) (put-text s (car p) now (cdr p)))))
(define (record-table s field) (store-value s field 'table))
;; How many records would lose what is typed in the field
(define (kinds-lost s id kind [to #f])
  (define f (field-of s id))
  (define after (set-field-kind s id kind to))
  (define now (field-of after id))
  (for/sum ([r (in-list (table-records s (record-table s id)))])
    (define before (record-text s r f))
    (if (or (string=? before "") (and (equal? kind "yes-no") (member (string-downcase before) '("yes" "no")))
            (and (not (equal? kind "yes-no")) (not (string=? "" (record-text after (store-thing after (thing-id r)) now)))))
        0 1)))

;; The names in a field become the records of a new table, each once, and the field leads to them
(define (table-from-field s id name)
  (define f (field-of s id))
  (define-values (s1 table) (new-table s name))
  (values (set-field-kind s1 id "link" table) table))

;; "Deposit" is a new field, and "Total = Hours * Rate" one that is worked out
(define (read-new-field words)
  (define m (regexp-match #px"^([^=]+)=(.*)$" words))
  (if m (values (string-trim (second m)) (string-trim (third m))) (values (string-trim words) #f)))

;; ---- the past ---------------------------------------------------------------------------------------

;; The file as it was when that step had been made, as it came to be in this copy
(define (store-after s x) (store-from-steps (reverse (memf (lambda (y) (equal? (step-id x) (step-id y))) (store-steps s)))))
;; The one record that a step is about, or #f
(define (step-about s x)
  (define ids (remove-duplicates (map change-id (step-changes x))))
  (and (= 1 (length ids)) (eq? 'record (store-value s (car ids) 'kind)) (car ids)))
;; The steps that changed a field of a record, the newest first, each with what it held from then on
(define (field-past s id f)
  (for*/list ([x (in-list (store-steps s))] [c (in-list (step-changes x))] #:when (and (equal? id (change-id c)) (eq? (field-key f) (change-field c))))
    (list x (value-text s f (change-after c)))))
