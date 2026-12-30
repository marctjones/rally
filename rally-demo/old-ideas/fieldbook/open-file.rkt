#lang racket/base
;; The file of a fieldbook, which other programs can read and change (FORMAT.md says how): JSON, first the tables as anybody would write
;; them, with names and plain values, a record on each line, and then what this program works from: the things and the steps, as
;; ../base/things.rkt writes them. When the tables say something else than the things do, another program or a person with a text editor
;; changed them. That becomes a step like any other: it has an author, it is in the list, and it can be taken back.
(require racket/contract/base racket/file racket/list racket/string json "../../../rally/work.rkt" "../base/things.rkt" "model.rkt" "making.rkt" "importing.rkt" "worlds.rkt")
(provide (contract-out [write-fieldbook! (->* (work? path-string?) ((listof draft?)) void?)]
                       [read-drafts (-> path-string? (listof draft?))]
                       [read-fieldbook (-> path-string? work?)]
                       [tables->jsexpr (-> things? (listof jsexpr?))]
                       [without-history (-> work? work?)]
                       [jsexpr->fieldbook (-> any/c work?)]))

(define format-name "fieldbook 2")
(define (bad what . more) (raise-user-error (format "This file can't be used: ~a." (apply format what more))))

;; ---- writing ----------------------------------------------------------------------------------------

;; Each field with the name that it has in the file. JSON has a name once in a record, and `id` is the record's own.
(define (names-in s table)
  (for/fold ([done '()] #:result (reverse done)) ([f (in-list (table-fields s table))])
    (define taken (cons "id" (map car done)))
    (define label (if (string=? "" (field-label f)) "Untitled" (field-label f)))
    (cons (cons (if (member label taken) (for/first ([i (in-naturals 2)] #:unless (member (format "~a (~a)" label i) taken)) (format "~a (~a)" label i)) label) f) done)))
(define (value-in s r f)
  (define v (thing-field r (field-key f)))
  (cond [(and (equal? "rule" (field-type f)) (not (rule-problem s f))) (so? s (thing-id r) (field-id f))]
        [(and (member (field-type f) '("number" "yes-no")) (or (real? v) (boolean? v))) v]
        [else (let ([t (record-text s r f)]) (if (string=? t "") (if (equal? "yes-no" (field-type f)) #f 'null) t))]))
;; pairs in order, since a person reads them
(define (field-pairs s name f)
  (append (list (cons 'name name) (cons 'kind (field-type f)))
          (case (field-type f)
            [("link") (list (cons 'to (if (field-to f) (table-name s (field-to f)) 'null)))]
            [("choice") (list (cons 'list (field-choices f)))]
            [("formula") (list (cons 'formula (formula->text s (field-formula f))))]
            [("rule") (list (cons 'rule (rule->text s (field-formula f))))]
            [else '()])))
(define (record-pairs s r names) (cons (cons 'id (thing-id r)) (for/list ([n (in-list names)]) (cons (string->symbol (car n)) (value-in s r (cdr n))))))
(define (tables->jsexpr s)
  (for/list ([t (in-list (tables s))])
    (define names (names-in s (thing-id t)))
    (hasheq 'name (thing-field t 'name) 'fields (for/list ([n (in-list names)]) (make-hasheq* (field-pairs s (car n) (cdr n))))
            'records (for/list ([r (in-list (table-records s (thing-id t)))]) (make-hasheq* (record-pairs s r names))))))
(define (make-hasheq* pairs) (for/hasheq ([p (in-list pairs)]) (values (car p) (cdr p))))

;; For somebody else: nothing in it of what was there before, nor of who did what. A script goes too, as it has what was typed when it was made
(define (without-history w)
  (define v (without-strays (work-value w)))
  (work-forget-steps (work-restart w (for/fold ([v v]) ([t (in-list (store-things v 'script))]) (remove-thing v (thing-id t))))))

(define (write-fieldbook! w path [drafts '()])
  (define s (work-value w))
  (define inside (work->jsexpr w))
  (call-with-atomic-output-file path
    (lambda (out _)
      (define (say . words) (for ([w (in-list words)]) (write-string w out)))
      (define (json v) (jsexpr->string v))
      (define (object pairs) (format "{~a}" (string-join (for/list ([p (in-list pairs)]) (format "~a: ~a" (json (symbol->string (car p))) (json (cdr p)))) ", ")))
      (define (lines xs indent) (for ([x (in-list xs)] [i (in-naturals 1)]) (say indent x (if (= i (length xs)) "\n" ",\n"))))
      (say "{\n\"format\": " (json format-name) ",\n\"tables\": [\n")
      (for ([t (in-list (tables s))] [i (in-naturals 1)])
        (define names (names-in s (thing-id t)))
        (say "  {\"name\": " (json (thing-field t 'name)) ",\n   \"fields\": [\n")
        (lines (for/list ([n (in-list names)]) (object (field-pairs s (car n) (cdr n)))) "    ")
        (say "   ],\n   \"records\": [\n")
        (lines (for/list ([r (in-list (table-records s (thing-id t)))]) (object (record-pairs s r names))) "    ")
        (say "   ]}" (if (= i (length (tables s))) "\n" ",\n")))
      (say "],\n\"inside\": {\n\"format\": " (json (hash-ref inside 'format)))
      (for ([part '(things steps)]) (say ",\n\"" (symbol->string part) "\": [\n") (lines (map json (hash-ref inside part)) "  ") (say "]"))
      (unless (null? drafts) (say ",\n\"what-ifs\": [\n") (lines (for/list ([d (in-list drafts)]) (json (draft->jsexpr d s))) "  ") (say "]"))
      (say "\n}\n}\n"))))

;; A what-if is written as what it has otherwise than the file: a thing whole, or null for one that it doesn't have. from: the same for the
;; value of the file that it was last brought up to, which is another only where the two didn't go together.
(define (draft->jsexpr d s)
  (define (against v)
    (for/hasheq ([id (in-list (remove-duplicates (append (hash-keys s) (hash-keys v))))] #:unless (equal? (hash-ref s id #f) (hash-ref v id #f)))
      (define e (hash-ref v id #f))
      (values (string->symbol id) (if e (hash-set e 'kind (symbol->string (hash-ref e 'kind))) 'null))))
  (hasheq 'name (draft-name d) 'by (draft-author d) 'from (against (draft-base d)) 'things (against (draft-value d))))
(define (read-drafts path)
  (define j (call-with-input-file path read-json))
  (define inside (and (hash? j) (hash-ref j 'inside #f)))
  (define told (if (hash? inside) (hash-ref inside 'what-ifs '()) '()))
  (define (wrong) (bad "a what-if in it is not right"))
  (unless (list? told) (wrong))
  (define s (if (null? told) no-things (work-value (jsexpr->work inside #:check problem-in))))
  (define (with changes)
    (define v (for/fold ([v s]) ([(k e) (in-hash changes)])
                (define id (string->immutable-string (symbol->string k)))
                (cond [(eq? e 'null) (hash-remove v id)]
                      [(and (hash? e) (string? (hash-ref e 'kind #f)) (exact-nonnegative-integer? (hash-ref e 'order #f))) (hash-set v id (hash-set e 'kind (string->symbol (hash-ref e 'kind))))]
                      [else (wrong)])))
    (if (problem-in v) (wrong) v))
  (for/list ([d (in-list told)])
    (unless (and (hash? d) (string? (hash-ref d 'name #f)) (string? (hash-ref d 'by #f)) (hash? (hash-ref d 'from #f)) (hash? (hash-ref d 'things #f))) (wrong))
    (draft (hash-ref d 'name) (hash-ref d 'by) (with (hash-ref d 'from)) (with (hash-ref d 'things)))))

;; ---- reading ----------------------------------------------------------------------------------------

(define (read-fieldbook path)
  (jsexpr->fieldbook (with-handlers ([exn:fail:read? (lambda (e) (bad "it is not written as JSON (~a)" (exn-message e)))]) (call-with-input-file path read-json))))

(define (jsexpr->fieldbook j)
  (unless (and (hash? j) (equal? format-name (hash-ref j 'format #f))) (bad "it does not say that it is a fieldbook"))
  (define inside (hash-ref j 'inside #f))
  (define w (if inside (jsexpr->work inside #:check problem-in) (work no-things #:check problem-in)))
  (define told (hash-ref j 'tables '()))
  (define who (hash-ref j 'changed-by "Another program"))
  (unless (string? who) (bad "changed-by is no name"))
  (unless (and (list? told) (andmap hash? told)) (bad "the tables are not right"))
  (define new (work-change w (if inside "Change the file from outside" "Begin the file") (lambda (s) (take-in-tables s told)) #:author who))
  (when (null? (tables (work-value new))) (bad "it has no table"))
  new)

(define (get h k ok? what) (define v (hash-ref h k #f)) (if (ok? v) v (bad "~a is not right" what)))
(define (take-in-tables s told)
  (define names (for/list ([t (in-list told)]) (get t 'name string? "a table's name")))
  (define with-tables (for/fold ([s s]) ([n (in-list names)] #:unless (table-called s n)) (define-values (s1 id _layout) (add-table s n)) s1))
  (define with-fields (for/fold ([s with-tables]) ([t (in-list told)] [n (in-list names)]) (take-in-fields s (table-called s n) t)))
  (define with-formulas (for/fold ([s with-fields]) ([t (in-list told)] [n (in-list names)]) (take-in-formulas s (table-called s n) t)))
  (for/fold ([now with-formulas]) ([t (in-list told)] [n (in-list names)]) (take-in-records now (table-called now n) t s)))
(define (objects t k n) (get t k (lambda (v) (and (list? v) (andmap hash? v))) (format "~a of ~a" k n)))
(define (known? s table name) (assoc name (names-in s table)))

(define (take-in-fields s table t)
  (for/fold ([s s]) ([f (in-list (if (hash-has-key? t 'fields) (objects t 'fields (hash-ref t 'name)) '()))])
    (define name (get f 'name string? "a field's name"))
    (cond [(known? s table name) s]
          [else
           (define kind (get f 'kind (lambda (k) (type/c k)) (format "the kind of ~a" name)))
           (define to (and (equal? kind "link") (or (table-called s (get f 'to string? (format "the table of ~a" name))) (bad "~a leads to a table that is not there" name))))
           (define-values (s1 _) (new-field s table name kind #:to to #:choices (let ([l (hash-ref f 'list '())]) (if (and (list? l) (andmap string? l)) l (bad "the list of ~a is not right" name)))))
           s1])))
;; when all fields are there, since a formula may name any of them
(define (take-in-formulas s table t)
  (for/fold ([s s]) ([f (in-list (hash-ref t 'fields '()))] #:when (member (hash-ref f 'kind) '("formula" "rule")))
    (define kind (hash-ref f 'kind))
    (define text (get f (string->symbol kind) string? (format "the ~a of ~a" kind (hash-ref f 'name))))
    (define there (cdr (known? s table (hash-ref f 'name))))
    (if (or (not (equal? kind (field-type there))) (string=? text ((if (equal? kind "rule") rule->text formula->text) s (field-formula there)))) s (set-formula s (field-id there) text))))

(define (words-of v name)
  (cond [(string? v) v] [(eq? v 'null) ""] [(boolean? v) (if v "Yes" "No")] [(rational? v) (number->string v)] [else (bad "a value of ~a is not right" name)]))
;; before: the file as its history tells it. Only what was there can have been taken out.
(define (take-in-records s table t before)
  (define rows (objects t 'records (hash-ref t 'name)))
  ;; a name that no field has yet: its kind is guessed from what there is
  (define s1
    (for/fold ([s s]) ([name (in-list (remove-duplicates (append-map (lambda (r) (sort (map symbol->string (hash-keys r)) string<?)) rows)))] #:unless (or (string=? name "id") (known? s table name)))
      (define-values (kind to) (guess-kind s name (for/list ([r (in-list rows)]) (words-of (hash-ref r (string->symbol name) 'null) name)) table))
      (define-values (s1 _) (new-field s table name kind #:to to))
      s1))
  (define names (names-in s1 table))
  ;; A link that was read before may have made this very record already, with nothing but its name
  (define title (car (rassoc-field (title-field s1 table) names)))
  (define (made-by-link s row used)
    (define id (record-called s table (words-of (hash-ref row (string->symbol title) 'null) title)))
    (and id (not (store-thing before id)) (not (hash-ref used id #f)) id))
  (define-values (s2 _used)
    (for/fold ([s s1] [used (hash)]) ([row (in-list rows)])
      (define said (hash-ref row 'id #f))
      (define old (and (string? said) (equal? table (record-table-id before said)) (store-thing before said)))
      (define there (if old said (made-by-link s row used)))
      (define-values (s1 id) (if there (values s there) (add-record s table)))
      (values
       (for/fold ([s s1]) ([n (in-list names)])
         (define f (cdr n))
         (define v (hash-ref row (string->symbol (car n)) (lambda () (if old (value-in before old f) 'null))))
         (cond [(or (worked-out? f) (and old (same? v (value-in before old f)))) s]
               [else
                (define words (words-of v (car n)))
                (define wrong (text-problem f words))
                (when wrong (bad "~a can't be ~s. It needs: ~a" (car n) words wrong))
                (put-text s id f words)]))
       (hash-set used id #t))))
  (define kept (for/hash ([r (in-list rows)]) (values (hash-ref r 'id #f) #t)))
  (for/fold ([s s2]) ([r (in-list (table-records before table))] #:unless (hash-ref kept (thing-id r) #f)) (remove-thing s (thing-id r))))
(define (rassoc-field f names) (findf (lambda (n) (equal? (field-id f) (field-id (cdr n)))) names))
(define (same? a b) (or (equal? a b) (and (real? a) (real? b) (= a b)) (and (member a '("" null #f)) (member b '("" null #f)) #t)))
