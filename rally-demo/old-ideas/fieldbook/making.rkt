#lang racket/base
;; What a person does to a file of records besides typing in it: a field gets another kind and what was typed in it comes along, a
;; name typed in a field becomes a record of its own, a list of names becomes a table. And the past: what a field held. All of it over model.rkt, without a window.
(require racket/contract/base racket/list racket/string "../../../rally/work.rkt" "../base/things.rkt" "../base/formula.rkt" "../base/past.rkt" "model.rkt")
(provide
 (contract-out
  [records-where (-> things? string? string? (or/c string? (listof thing?)))]  ; those for which a rule, as a person writes it, is so; or what is wrong with it
  [field-of (-> things? string? (or/c #f field?))]
  [table-name (-> things? string? string?)]
  [table-called (-> things? string? (or/c #f string?))]
  [field-called (-> things? string? string? (or/c #f field?))]
  [record-called (-> things? string? string? (or/c #f string?))]
  [title-field (-> things? string? (or/c #f field?))]
  [new-table (-> things? string? (values things? string?))]
  [new-field (->* (things? string? string? string?) (#:to (or/c #f string?) #:choices (listof string?) #:formula string? #:width exact-positive-integer?) (values things? string?))]
  [remove-field (-> things? string? things?)]
  [rule-wrong (-> things? string? string? string? (or/c #f string?))]    ; why this can't be the rule of the field of that name, or of a new one
  [problem-in (-> any/c (or/c #f string?))]
  [without-strays (-> things? things?)]
  [record-names (-> things? (hash/c string? thing?))]
  [mentions (-> things? string? (listof thing?))]
  [called-or-new (-> things? string? string? (values things? string?))]
  [put-text (-> things? string? field? string? things?)]
  [set-field-kind (->* (things? string? string?) ((or/c #f string?)) things?)]
  [kinds-lost (->* (things? string? string?) ((or/c #f string?)) exact-nonnegative-integer?)]
  [table-from-field (-> things? string? string? (values things? string?))]
  [read-new-field (-> string? (values string? (or/c #f "formula" "rule") (or/c #f string?)))]
  ;; ---- the past
  [moment-about (-> moment? (or/c #f string?))]
  [field-past (-> work? string? field? (listof (list/c moment? string?)))]))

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
;; A rule may name its own field, so it is read with the field there
(define (rule-wrong s table name text)
  (define there (field-called s table name))
  (define-values (with id) (if there (values s (field-id there)) (add-field s table name "rule" #:formula "no")))
  (define read (text->rule with table text))
  (if (wrong? read) (wrong-words read) (let ([s (set-formula with id text)]) (rule-problem s (field-of s id)))))
(define (remove-field s id)
  (define boxes (filter (lambda (p) (equal? id (thing-field p 'field))) (store-things s 'part)))
  (for/fold ([s (remove-thing s id)]) ([p (in-list boxes)]) (remove-thing s (thing-id p))))

;; What a file can't do without: the check of a fieldbook's work, for a file that is read and for a step that is to be taken back
(define (problem-in s)
  (define stray (for/first ([t (in-list (store-things s '(record field layout)))] #:unless (let ([o (store-thing s (thing-field t 'table))]) (and o (eq? 'table (thing-kind o))))) t))
  (cond [(null? (tables s)) "A fieldbook needs a table"]
        [stray (format "It would leave a ~a without its table" (thing-kind stray))]
        [(findf (lambda (t) (not (= 1 (count (lambda (l) (equal? (thing-id t) (thing-field l 'table))) (store-things s 'layout))))) (tables s)) "A table needs its form"]
        [else #f]))
;; Records keep what is under a field that was removed, so that it can come back. A copy for others has none of that.
(define (without-strays s)
  (define known (for/hash ([t (in-list (store-things s 'field))]) (values (string->symbol (thing-field t 'key)) #t)))
  (for/fold ([s s]) ([r (in-list (store-things s 'record))])
    (define e (hash-ref s (thing-id r)))
    (hash-set s (thing-id r) (for/hasheq ([(k v) (in-hash e)] #:when (or (memq k '(kind order table)) (hash-ref known k #f))) (values k v)))))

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
  (cond [(worked-out? f) s]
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
  ;; a formula and a rule are different texts, so neither is taken for the other
  (if (member kind '("formula" "rule")) (if (equal? kind (field-type f)) s3 (set-field s3 id 'formula '("")))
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

;; "Deposit" is a new field, "Total = Hours * Rate" one that is worked out, and "Late if Due is before today" one by rules
(define (read-new-field words)
  (define rule (regexp-match #px"^([^=]*?[^=\\s])\\s+(?i:if)\\s+(.*)$" words))
  (define formula (regexp-match #px"^([^=]+)=(.*)$" words))
  (cond [rule (values (string-trim (second rule)) "rule" (third rule))]
        [formula (values (string-trim (second formula)) "formula" (string-trim (third formula)))]
        [else (values (string-trim words) #f #f)]))

;; ---- names in what is written -----------------------------------------------------------------------

;; The names by which records are found in a longer text, each with its record: not a number, nor a word of two letters
(define (record-names s)
  (for*/hash ([t (in-list (tables s))] [r (in-list (table-records s (thing-id t)))] [name (in-value (record-title s (thing-id r)))]
              #:when (and (> (string-length name) 2) (regexp-match? #px"\\p{L}" name) (not (string=? name "Untitled"))))
    (values name r)))
;; The records in whose longer texts the name of this one stands
(define (mentions s id)
  (define name (record-title s id))
  (define rx (and (hash-ref (record-names s) name #f) (pregexp (format "(?<!\\p{L})(?<!\\p{N})~a(?!\\p{L})(?!\\p{N})" (regexp-quote name)))))
  (if rx
      (for*/list ([t (in-list (tables s))] [long (in-value (filter (lambda (f) (equal? "long" (field-type f))) (table-fields s (thing-id t))))] #:when (pair? long)
                  [r (in-list (table-records s (thing-id t)))] #:when (and (not (equal? id (thing-id r))) (ormap (lambda (f) (regexp-match? rx (record-text s r f))) long)))
        r)
      '()))

;; ---- the past ---------------------------------------------------------------------------------------

;; The one record that a step is about, or #f
(define (moment-about m)
  (define ids (moment-touched m))
  (and (= 1 (length ids)) (record-table-id (moment-value m) (car ids)) (car ids)))
;; The moments that changed a field of a record, the newest first, each with what it held from then on
(define (field-past w id f)
  (for/list ([m (in-list (work-past w))] #:when (moment-changed? m id (field-key f)))
    (list m (value-text (moment-value m) f (store-value (moment-value m) id (field-key f))))))

(define (records-where s table rule)
  (define wrong (rule-wrong s table "What is asked here" rule))
  (cond [wrong (string-replace wrong ", What is asked here." ".")]
        [else (define-values (with id) (add-field s table "What is asked here" "rule" #:formula rule))
              (filter (lambda (r) (so? with (thing-id r) id)) (table-records s table))]))
