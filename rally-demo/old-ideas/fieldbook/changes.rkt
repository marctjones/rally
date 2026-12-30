#lang racket/base
;; Changes to a file of records as plain data (JSON values), by the names that a person sees. An assistant proposes them, and nothing
;; happens before somebody says yes: then all of them are one step. What they would do is found by doing it, to a copy.
;;
;;   {"do": "add table", "table": "Suppliers"}
;;   {"do": "add field", "table": "Repairs", "field": "Deposit", "kind": "number"}     also "list": [...], "to": a table, "formula": "Hours * 2"
;;   {"do": "table from field", "table": "Parts", "field": "Supplier", "name": "Suppliers"}
;;   {"do": "set", "table": "Repairs", "record": "New bridge", "field": "Status", "value": "Done"}
;;   {"do": "add record", "table": "Customers", "values": {"Name": "Dana"}}
(require racket/contract/base racket/list racket/match racket/string json "../base/store.rkt" "../base/formula.rkt" "../records/model.rkt" "making.rkt")
(provide
 (contract-out
  [struct suggestion ([title string?] [why string?] [author string?] [changes (listof jsexpr?)])]
  [apply-changes (-> store? any/c (or/c store? string?))]          ; or why it can't be done
  [change-words (-> any/c string?)]
  [effects (->* (store? store?) (exact-nonnegative-integer?) (listof string?))]))

(struct suggestion (title why author changes) #:transparent)

(define (apply-changes s changes)
  (define (no! . words) (raise (problem (apply format words))))
  (define (get c k [ok? string?]) (define v (and (hash? c) (hash-ref c k #f))) (if (ok? v) v (no! "A change has no ~a that can be used." k)))
  (define (named c k) (define v (string-trim (get c k))) (if (<= 1 (string-length v) 80) v (no! "~s is no name for a ~a." v k)))
  (define (table s c [k 'table]) (define n (get c k)) (or (table-called s n) (no! "There is no table called ~a." n)))
  (define (field s c) (define n (get c 'field)) (or (field-called s (table s c) n) (no! "~a has no field called ~a." (get c 'table) n)))
  (define (one c s)
    (case (get c 'do)
      [("add table")
       (when (table-called s (named c 'table)) (no! "There is a table called ~a already." (get c 'table)))
       (define-values (s1 _) (new-table s (named c 'table)))
       s1]
      [("add field")
       (define t (table s c))
       (when (field-called s t (named c 'field)) (no! "~a has a field called ~a already." (get c 'table) (get c 'field)))
       (define formula (hash-ref c 'formula #f))
       (define kind (if (string? formula) "formula" (hash-ref c 'kind "text")))
       (unless (and (type/c kind) (or (string? formula) (not (equal? kind "formula")))) (no! "~a is no kind of field." kind))
       (define list-of (hash-ref c 'list '()))
       (unless (and (list? list-of) (andmap string? list-of)) (no! "The list of ~a is not right." (get c 'field)))
       (when (string? formula) (let ([read (parse-formula formula)]) (when (wrong? read) (no! "The formula of ~a can't be read. ~a" (get c 'field) (wrong-words read)))))
       (define-values (s1 _) (new-field s t (named c 'field) kind #:choices list-of #:formula (or formula "") #:to (and (equal? kind "link") (table s c 'to))))
       s1]
      [("table from field")
       (define f (field s c))
       (when (table-called s (named c 'name)) (no! "There is a table called ~a already." (get c 'name)))
       (when (member (field-type f) '("formula" "link")) (no! "~a holds no names of its own." (field-label f)))
       (define-values (s1 _) (table-from-field s (field-id f) (named c 'name)))
       s1]
      [("set")
       (define f (field s c))
       (define id (or (record-called s (table s c) (get c 'record)) (no! "~a has no record called ~a." (get c 'table) (get c 'record))))
       (put s id f (get c 'value value?))]
      [("add record")
       (define t (table s c))
       (define-values (s1 id) (add-record s t))
       (for/fold ([s s1]) ([(k v) (in-hash (get c 'values hash?))])
         (put s id (or (field-called s t (symbol->string k)) (no! "~a has no field called ~a." (get c 'table) k)) v))]
      [else (no! "~s is nothing that can be done." (get c 'do))]))
  (define (put s id f v)
    (unless (value? v) (no! "The value for ~a is not right." (field-label f)))
    (define words (cond [(string? v) v] [(boolean? v) (if v "Yes" "No")] [else (number->string v)]))
    (when (equal? "formula" (field-type f)) (no! "~a is worked out, so it can't be set." (field-label f)))
    (let ([wrong (text-problem f words)]) (when wrong (no! "~a can't be ~s. It needs: ~a." (field-label f) words wrong)))
    (put-text s id f words))
  (with-handlers ([problem? problem-words])
    (unless (and (pair? changes) (list? changes) (<= (length changes) 500)) (no! "There is nothing to do."))
    (foldl one s changes)))
(define (value? v) (or (string? v) (boolean? v) (rational? v)))

(define (change-words c)
  (define (get k) (hash-ref c k ""))
  (match (get 'do)
    ["add table" (format "New table: ~a" (get 'table))]
    ["add field" (format "New field in ~a: ~a~a" (get 'table) (get 'field) (cond [(hash-ref c 'formula #f) => (lambda (f) (format " = ~a" f))] [else ""]))]
    ["table from field" (format "~a of ~a becomes a table, ~a" (get 'field) (get 'table) (get 'name))]
    ["set" (format "~a, ~a: ~a" (get 'record) (get 'field) (get 'value))]
    ["add record" (format "New record in ~a" (get 'table))]
    [_ "Something else"]))

;; What is another than before, in words: tables and fields that came, records that came, and results that changed
(define (effects before after [most 8])
  (define (new-in things) (filter (lambda (t) (not (store-thing before (thing-id t)))) things))
  (define came
    (append
     (for/list ([t (in-list (new-in (tables after)))])
       (define rs (map (lambda (r) (record-title after (thing-id r))) (table-records after (thing-id t))))
       (format "~a: a table~a" (thing-field t 'name) (if (null? rs) "" (format " of ~a: ~a" (length rs) (string-join (shortened (sort rs string-ci<?) 5) ", ")))))
     (for/list ([t (in-list (tables before))] #:do [(define n (length (new-in (table-records after (thing-id t)))))] #:when (positive? n))
       (format "~a: ~a new record~a" (thing-field t 'name) n (if (= n 1) "" "s")))))
  (define cells
    (for*/list ([t (in-list (tables before))] [f (in-list (table-fields after (thing-id t)))] [r (in-list (table-records before (thing-id t)))]
                [now (in-value (store-thing after (thing-id r)))] #:when now
                [old (in-value (let ([g (findf (lambda (g) (equal? (field-id f) (field-id g))) (table-fields before (thing-id t)))]) (if g (record-text before r g) "")))]
                [new (in-value (record-text after now f))] #:unless (string=? old new))
      (format "~a, ~a: ~a" (record-title after (thing-id r)) (field-label f) (if (string=? old "") new (format "~a, and was ~a" (if (string=? new "") "empty" new) old)))))
  (append came (shortened cells (max 1 (- most (length came))))))
(define (shortened xs n) (if (<= (length xs) n) xs (append (take xs n) (list (format "and ~a more" (- (length xs) n))))))
