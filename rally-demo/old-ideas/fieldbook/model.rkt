#lang racket/base
;; Records as FileMaker has them: a person draws a form, and the data follows. All of it is one value (../base/things.rkt), the value of a
;; work, so that tables, fields and forms have authors, can be undone and travel between copies just as the records do:
;;
;;   table    name
;;   field    table, key, label, type, choices, to (the table whose records a link leads to), formula (of one that is worked out)
;;   layout   table, name
;;   part     layout, field, row, column, width, lines: a box on a form that shows a field
;;   record   table, and a value under the key of each field
;;
;; A box that is taken off a form leaves the field and what was typed in it; both are there again when it is put back.
(require racket/contract/base racket/list racket/match racket/string "../base/things.rkt" "../base/formula.rkt" "rules.rkt")
(provide
 grid-columns
 (contract-out
  [struct field ([id string?] [key symbol?] [label string?] [type type/c] [choices (listof string?)] [to (or/c #f string?)] [formula list?])]
  [struct part ([id string?] [field field?] [row exact-nonnegative-integer?] [column exact-nonnegative-integer?] [width exact-positive-integer?] [lines exact-positive-integer?])]
  [type/c contract?]
  [types (listof (cons/c string? string?))]
  ;; ---- making
  [add-table (-> things? string? (values things? string? string?))]
  [add-field (->* (things? string? string? type/c) (#:key (or/c #f symbol?) #:choices (listof string?) #:to (or/c #f string?) #:formula string?) (values things? string?))]
  [add-part (->* (things? string? string? natural/c natural/c) (#:width exact-positive-integer? #:lines exact-positive-integer?) (values things? string?))]
  [add-record (->* (things? string?) ((hash/c symbol? any/c)) (values things? string?))]
  ;; ---- asking
  [tables (-> things? (listof thing?))]
  [table-fields (-> things? string? (listof field?))]
  [table-layout (-> things? string? string?)]
  [layout-parts (-> things? string? (listof part?))]
  [table-records (-> things? string? (listof thing?))]
  [record-title (-> things? string? string?)]
  [record-table-id (-> things? string? (or/c #f string?))]
  [record-text (-> things? thing? field? string?)]
  [value-text (-> things? field? any/c string?)]
  [text-problem (-> field? string? (or/c #f string?))]
  [text->value (-> things? field? string? any/c)]
  ;; ---- fields that are worked out
  [worked-out? (-> field? boolean?)]
  [record-how (-> things? string? field? how?)]
  [formula->text (-> things? list? string?)]
  [text->formula (-> things? string? string? list?)]
  [set-formula (-> things? string? string? things?)]
  [reckon (-> things? string? string? how?)]                                  ; what a formula that is only typed gives for a record
  [field-paths (-> things? field? (listof (listof string?)))]                 ; the names in its formula: `A of B` as (B A), the way they are followed
  [paths-in (-> things? list? (listof (listof string?)))]
  [named-from (-> things? string? string? (or/c #f field? thing?))]           ; what a name means in a record's formula: a field, or a table that leads here
  ;; ---- rules: when something is so
  [struct ref ([quantifier string?] [via (or/c #f string?)] [not? boolean?] [what string?])]     ; a condition that asks for another yes or no
  [text->rule (-> things? string? string? (or/c list? wrong?))]
  [rule->text (-> things? list? string?)]
  [rule-ways (-> field? (listof (listof (or/c ref? string? list?))))]         ; the ways, each a list of conditions: a ref, or a formula in pieces
  [condition->text (-> things? any/c string?)]
  [so? (-> things? string? string? boolean?)]                                 ; is a yes or no of a record so?
  [way-so? (-> things? string? any/c boolean?)]                               ; does a condition hold for a record?
  [found-by (-> things? string? field? (or/c #f (cons/c natural/c natural/c)))]  ; the number of the way by which it is so, and its place in the order of finding
  [ref-records (-> things? string? ref? (listof string?))]
  [rule-problem (-> things? field? (or/c #f string?))]
  [leads-to (-> things? string? (or/c field? thing?) (listof string?))]       ; the records that it leads to from there
  [leading-here (-> things? string? (listof (cons/c field? (listof thing?))))]
  ;; ---- finding and sorting
  [find-records (-> things? (listof thing?) (hash/c string? string?) (listof thing?))]
  [sort-records (-> things? (listof thing?) field? (listof thing?))]
  [categories (-> things? (listof thing?) field? (listof (cons/c string? (listof thing?))))]
  ;; ---- changing the form
  [place-part (-> things? string? integer? integer? things?)]
  [size-part (-> things? string? integer? integer? things?)]
  [free-row (-> things? string? natural/c)]))

(define natural/c exact-nonnegative-integer?)
(define grid-columns 12)          ; a form has as many columns, and a box lies on some of them
(define types '(("text" . "Text") ("long" . "Several lines") ("number" . "Number") ("date" . "Date") ("yes-no" . "Yes or no") ("choice" . "One of a list") ("link" . "Another record") ("formula" . "Worked out") ("rule" . "Yes or no, by rules")))
(define (worked-out? f) (and (member (field-type f) '("formula" "rule")) #t))
(define type/c (lambda (v) (and (string? v) (assoc v types) #t)))
(struct field (id key label type choices to formula) #:transparent)
(struct part (id field row column width lines) #:transparent)

;; ---- making -----------------------------------------------------------------------------------------

;; -> the value, the table's id and the id of its form
(define (add-table s name)
  (define-values (s1 table) (add-thing s 'table (hasheq 'name name)))
  (define-values (s2 layout) (add-thing s1 'layout (hasheq 'table table 'name "Form")))
  (values s2 table layout))
;; Without a key its own id is the key, so that two fields made apart are never taken for one
(define (add-field s table label type #:key [key #f] #:choices [choices '()] #:to [to #f] #:formula [formula ""])
  (define-values (s1 id) (add-thing s 'field (hasheq 'table table 'label label 'type type 'choices choices 'to (or to #f))))
  (define s2 (set-field s1 id 'key (if key (symbol->string key) id)))
  (values (if (member type '("formula" "rule")) (set-formula s2 id formula) s2) id))
(define (add-part s layout field-id row column #:width [width 4] #:lines [lines 1])
  (add-thing s 'part (hasheq 'layout layout 'field field-id 'row row 'column column 'width width 'lines lines)))
(define (add-record s table [values-of (hasheq)])
  (add-thing s 'record (for/fold ([h (hasheq 'table table)]) ([(k v) (in-hash values-of)]) (hash-set h k v))))

;; ---- asking -----------------------------------------------------------------------------------------

;; What was asked of a value is kept as long as the value is: it never changes, and a table asks the same for every cell
(define asked (make-weak-hasheq))
(define-syntax-rule (once s key e) (let ([h (hash-ref! asked s make-hash)] [k key]) (hash-ref h k (lambda () (define v e) (hash-set! h k v) v))))
(define (of s kind owner id)
  (hash-ref (once s (list kind owner) (for/fold ([h (hash)] #:result (for/hash ([(k v) (in-hash h)]) (values k (reverse v)))) ([t (in-list (store-things s kind))])
                                        (hash-update h (thing-field t owner) (lambda (l) (cons t l)) '())))
            id '()))
(define (tables s) (once s 'tables (store-things s 'table)))
(define (thing->field t)
  (field (thing-id t) (string->symbol (thing-field t 'key (thing-id t))) (thing-field t 'label) (thing-field t 'type "text") (thing-field t 'choices '()) (thing-field t 'to #f)
         (let ([f (thing-field t 'formula '())]) (if (list? f) f '()))))
(define (table-fields s table) (once s (list 'fields table) (map thing->field (of s 'field 'table table))))
(define (table-layout s table) (thing-id (first (of s 'layout 'table table))))
(define (layout-parts s layout)
  (define fields (for/hash ([t (in-list (store-things s 'field))]) (values (thing-id t) (thing->field t))))
  (sort (for*/list ([t (in-list (of s 'part 'layout layout))] [f (in-value (hash-ref fields (thing-field t 'field) #f))] #:when f)
          (part (thing-id t) f (thing-field t 'row 0) (thing-field t 'column 0) (thing-field t 'width 4) (thing-field t 'lines 1)))
        (lambda (a b) (or (< (part-row a) (part-row b)) (and (= (part-row a) (part-row b)) (< (part-column a) (part-column b)))))))
(define (table-records s table) (of s 'record 'table table))
(define (record-table-id s id) (define t (store-thing s id)) (and t (eq? 'record (thing-kind t)) (thing-field t 'table)))

;; A record is called by what is in its table's first field
(define (record-title s id)
  (define t (store-thing s id))
  (define f (and t (eq? 'record (thing-kind t)) (let ([fs (table-fields s (thing-field t 'table))]) (and (pair? fs) (first fs)))))
  (define words (if f (value-text s f (thing-field t (field-key f))) ""))
  (if (string=? words "") "Untitled" words))
(define (value-text s f v)
  (cond [(eq? v 'absent) ""]
        [(boolean? v) (if v "Yes" "No")]
        [(and (equal? "link" (field-type f)) (string? v)) (cond [(string=? v "") ""] [(store-thing s v) (record-title s v)] [else "(removed)"])]
        [(number? v) (number->string v)]
        [(string? v) v]
        [else ""]))
(define (record-text s r f)
  (if (worked-out? f) (value->words (how-value (record-how s (thing-id r) f))) (typed-text s r f)))
(define (typed-text s r f) (value-text s f (thing-field r (field-key f) (if (equal? "yes-no" (field-type f)) #f ""))))
(define (text-problem f t)
  (cond [(string=? (string-trim t) "") #f]
        [else
         (case (field-type f)
           [("number") (and (not (plain-number t)) "A number")]
           [("date") (and (not (date? t)) "Year-month-day, as 2027-03-15")]
           [else #f])]))
(define (plain-number t)
  (define n (string->number (string-trim t) 10))
  (and (real? n) (if (exact-integer? n) n (let ([x (exact->inexact n)]) (and (< -inf.0 x +inf.0) x)))))
(define (date? t)
  (match (regexp-match #px"^(\\d{4})-(\\d\\d)-(\\d\\d)$" (string-trim t))
    [(list _ y m d)
     (define-values (year month day) (apply values (map string->number (list y m d))))
     (define leap? (and (zero? (modulo year 4)) (or (positive? (modulo year 100)) (zero? (modulo year 400)))))
     (and (<= 1 month 12) (<= 1 day (case month [(2) (if leap? 29 28)] [(4 6 9 11) 30] [else 31])))]
    [_ #f]))
;; What a text stands for in a field. A link is given by the title of the record.
(define (text->value s f t)
  (case (field-type f)
    [("number") (or (plain-number t) "")]
    [("date") (string-trim t)]
    [("yes-no") (string-ci=? t "yes")]
    [("link") (or (for/first ([r (in-list (table-records s (field-to f)))] #:when (string=? t (record-title s (thing-id r)))) (thing-id r)) "")]
    [else t]))
;; The records whose links lead to this one, by the field that does it: the same links from the other end
(define (leading-here s id)
  (define table (record-table-id s id))
  (for*/list ([t (in-list (tables s))] [f (in-list (table-fields s (thing-id t)))] #:when (and (equal? "link" (field-type f)) (equal? table (field-to f)))
              [there (in-value (filter (lambda (r) (equal? id (thing-field r (field-key f)))) (table-records s (thing-id t))))] #:when (pair? there))
    (cons f there)))

;; ---- fields that are worked out ---------------------------------------------------------------------

;; A formula is kept as pieces: words of it, and (list id) where a field or a table is named, so that it still holds after one got
;; another name. What a name means goes by where it stands: in Name of Customer, Name is a field of the customers.
(define (named-here s table name)
  (define (same? label) (string-ci=? label name))
  (or (findf (lambda (f) (same? (field-label f))) (table-fields s table))
      (findf (lambda (t) (and (same? (thing-field t 'name)) (pair? (ways-here s (thing-id t) table)))) (tables s))))
(define (ways-here s from to) (filter (lambda (f) (and (equal? "link" (field-type f)) (equal? to (field-to f)))) (table-fields s from)))
(define (text->formula s table text)
  (define read (parse-formula text))
  (define named
    (if (wrong? read) '()
        (append*
         (for/list ([path (in-list (formula-paths read))])
           (let loop ([left (reverse path)] [table table])
             (define there (and table (pair? left) (named-here s table (name-at-name (car left)))))
             (cond [(not there) '()]
                   [(field? there) (cons (cons (car left) (field-id there)) (loop (cdr left) (and (equal? "link" (field-type there)) (field-to there))))]
                   [else (cons (cons (car left) (thing-id there)) (loop (cdr left) (thing-id there)))]))))))
  (define-values (pieces end)
    (for/fold ([pieces '()] [at 0]) ([n (in-list (sort named < #:key (lambda (n) (name-at-start (car n)))))])
      (values (list* (list (cdr n)) (substring text at (name-at-start (car n))) pieces) (name-at-end (car n)))))
  (filter (lambda (p) (not (equal? p ""))) (reverse (cons (substring text end) pieces))))
(define (formula->text s pieces)
  (string-append*
   (for/list ([p (in-list pieces)])
     (match p
       [(? string?) p]
       [(list (? string? id)) (define t (store-thing s id)) (if t (name->text (thing-field t (if (eq? 'table (thing-kind t)) 'name 'label))) "[a field that was removed]")]
       [_ ""]))))
(define (set-formula s id text)
  (define table (store-value s id 'table))
  (define read (if (equal? "rule" (store-value s id 'type)) (text->rule s table text) (text->formula s table text)))
  (set-field s id 'formula (if (wrong? read) (list text) read)))

(define (reckon s id text)
  (define read (parse-formula text))
  (if (wrong? read) (how text (problem (wrong-words read)) '() #f id) (reckon-read s id read)))
(define (reckon-read s id read) (evaluate read (lambda (name from) (look-up s (or from id) name '()))))
(define (field-paths s f) (paths-in s (field-formula f)))
(define (paths-in s pieces)
  (define read (parse-formula (formula->text s pieces)))
  (if (wrong? read) '() (for/list ([p (in-list (formula-paths read))]) (reverse (map name-at-name p)))))
(define (named-from s id name) (named-here s (record-table-id s id) name))
(define (leads-to s id there)
  (define r (store-thing s id))
  (cond [(field? there) (define v (and (equal? "link" (field-type there)) (thing-field r (field-key there)))) (if (and (string? v) (store-thing s v)) (list v) '())]
        [else (map thing-id (records-leading s there r))]))
(define (records-leading s table r)
  (define ways (ways-here s (thing-id table) (thing-field r 'table)))
  (define (by w) (filter (lambda (t) (equal? (thing-id table) (thing-field t 'table))) (of s 'record (field-key w) (thing-id r))))
  (cond [(null? ways) '()]
        [(null? (cdr ways)) (by (car ways))]
        [else (define found (for*/hash ([w (in-list ways)] [t (in-list (by w))]) (values (thing-id t) #t))) (filter (lambda (t) (hash-ref found (thing-id t) #f)) (table-records s (thing-id table)))]))
(define (record-how s id f) (if (equal? "rule" (field-type f)) (concluded s id f) (work-out s id f '())))
(define (work-out s id f under)
  (define me (cons id (field-id f)))
  (once s (list 'how me)
    (let ([read (once s (list 'read (field-id f)) (parse-formula (formula->text s (field-formula f))))])
      (define (failed words) (how (field-label f) (problem words) '() #f id))
      (cond [(member me under) (failed (format "~a would need its own result to work it out." (field-label f)))]
            [(wrong? read) (failed (wrong-words read))]
            [else (evaluate read (lambda (name from) (look-up s (or from id) name (cons me under))))]))))
(define (look-up s id name under)
  (define r (store-thing s id))
  (define there (named-here s (thing-field r 'table) name))
  (define (->item r) (item (thing-id r) (record-title s (thing-id r))))
  (cond
    [(field? there)
     (define v (thing-field r (field-key there)))
     (case (field-type there)
       [("formula") (work-out s id there under)]
       [("rule") (concluded s id there)]
       [("link") (define to (and (string? v) (store-thing s v))) (if to (->item to) 'empty)]
       [("yes-no") (eq? v #t)]
       [("number") (if (real? v) (exact v) 'empty)]
       [else (if (and (string? v) (not (string=? "" (string-trim v)))) v 'empty)])]
    [there
     (map ->item (records-leading s there r))]
    [(string-ci=? name "today") (let ([d (seconds->date (current-seconds))]) (days->date (+ (date->days (format "~a-01-01" (date-year d))) (date-year-day d))))]
    [else 'unknown]))

;; ---- rules ------------------------------------------------------------------------------------------

;; A field of the kind "rule" holds when it is so, as the ways, each a list of conditions (rules.rkt). A condition is ("is" quantifier via
;; not what), where via and what are ids and via is "" for the record itself, or ("so" piece ...), a formula in pieces that gives yes or no.
;; What the names mean is settled when a rule is written, so that it still holds after a field got another name.
(struct ref (quantifier via not? what) #:transparent)
(define (rule-ways f)
  (if (and (pair? (field-formula f)) (andmap list? (field-formula f)))
      (for/list ([way (in-list (field-formula f))])
        (for/list ([c (in-list way)])
          (match c [(list "is" q via not? what) (ref q (and (not (equal? via "")) via) not? what)] [(cons "so" pieces) pieces])))
      '()))

;; -> what the field holds, or what is wrong with the words, as a person can mend it
(define (text->rule s table text)
  (define (stop! words) (raise (wrong words 0)))
  (define (name-of n) (if (regexp-match? #rx"^\\[.*\\]$" n) (substring n 1 (sub1 (string-length n))) n))
  (define (label t) (thing-field (store-thing s t) 'name))
  (define (yes-or-no table name)
    (define f (findf (lambda (f) (string-ci=? name (field-label f))) (table-fields s table)))
    (and f (member (field-type f) '("rule" "yes-no")) f))
  (define (called in) (string-join (map field-label (table-fields s in)) ", "))
  (define (as-formula t)
    (define made (plain->formula t))
    ;; Status is Done, for Status is "Done": the words of a list, and the names of records, need no quotes
    (define c (comparison made))
    (define left (and c (named-here s table (name-of (first c)))))
    (define words (and c (name-of (third c))))
    (define quoted
      (and left (field? left) (member (second c) '("=" "<>")) (not (regexp-match? #rx"\"" words)) (not (named-here s table words)) (not (member (string-downcase words) '("empty" "yes" "no")))
           (or (and (equal? "choice" (field-type left)) (findf (lambda (x) (string-ci=? x words)) (field-choices left)))
               (and (equal? "link" (field-type left)) (for/or ([r (in-list (table-records s (field-to left)))]) (let ([n (record-title s (thing-id r))]) (and (string-ci=? n words) n)))))))
    (define formula (if quoted (format "~a ~a \"~a\"" (first c) (second c) quoted) made))
    (define read (parse-formula formula))
    (when (wrong? read) (stop! (format "~s can't be read. ~a" t (wrong-words read))))
    (for ([path (in-list (formula-paths read))])
      (let loop ([left (reverse (map name-at-name path))] [table table])
        (define there (named-here s table (car left)))
        (cond [there (when (pair? (cdr left))
                       (define next (if (field? there) (field-to there) (thing-id there)))
                       (if next (loop (cdr left) next) (stop! (format "In ~s, ~a leads to no other record." t (car left)))))]
              [(string-ci=? "today" (car left)) (void)]
              [else (stop! (format "In ~s, nothing is called ~a. ~a has: ~a." t (car left) (label table) (called table)))])))
    (cons "so" (text->formula s table formula)))
  (define (condition t)
    (when (string=? t "") (stop! "A condition is missing beside an \"and\" or \"or\"."))
    (match (condition-parts t)
      [#f (as-formula t)]
      [(list "the" "" not? n) (define f (yes-or-no table (name-of n))) (if f (list "is" "the" "" not? (field-id f)) (as-formula t))]
      [(list q via not? n)
       (define there (named-here s table (name-of via)))
       (define from (and there (if (field? there) (field-to there) (thing-id there))))
       (define f (and from (yes-or-no from (name-of n))))
       (cond
         [(and (equal? q "the") there (field? there)) (if f (list "is" "the" (field-id there) not? (field-id f)) (as-formula t))]
         [(equal? q "the") (if (and there f) (stop! (format "There can be several ~a: say any ~a, no ~a or every ~a." (label from) (label from) (label from) (label from))) (as-formula t))]
         [(not there) (stop! (format "In ~s, nothing is called ~a. ~a has: ~a." t (name-of via) (label table) (called table)))]
         [(field? there) (stop! (format "~a is one thing. Say: ~a is ~a~a." (field-label there) (field-label there) (if not? "not " "") (name-of n)))]
         [(not f) (stop! (format "In ~s, ~a has no yes or no called ~a. It has: ~a." t (label from) (name-of n)
                                 (let ([l (filter (lambda (f) (member (field-type f) '("rule" "yes-no"))) (table-fields s from))]) (if (null? l) "none" (string-join (map field-label l) ", ")))))]
         [else (list "is" q (thing-id there) not? (field-id f))])]))
  (with-handlers ([wrong? values])
    (define ways (text->ways text))
    (when (null? ways) (stop! "Say when it is so, such as: Due is before 2027-03-17 and Status is not \"Done\"."))
    (for/list ([way (in-list ways)]) (map condition way))))

(define (condition->text s c)
  (define (called id) (define t (store-thing s id)) (if t (name->text (thing-field t (if (eq? 'table (thing-kind t)) 'name 'label))) "[a field that was removed]"))
  (match c
    [(ref "the" #f not? what) (string-append (if not? "not " "") (called what))]
    [(ref q via not? what) (format "~a~a is ~a~a" (if (equal? q "the") "" (string-append q " ")) (called via) (if not? "not " "") (called what))]
    [pieces (formula->plain (formula->text s pieces))]))
(define (rule->text s pieces)
  (cond [(and (pair? pieces) (string? (first pieces))) (first pieces)]
        [else (string-join (for/list ([way (in-list (rule-ways (field "" 'x "" "rule" '() #f pieces)))]) (string-join (map (lambda (c) (condition->text s c)) way) " and ")) "\nor if ")]))

;; What a rule goes by among the fields that are worked out: (cons id settled?). settled?: it has to be known before the rule is asked, as for
;; anything that is denied, and for what a formula goes by
(define (goes-by s f)
  (define (through-formula names table)
    (let loop ([names names] [table table])
      (define there (and table (named-here s table (car names))))
      (cond [(not there) '()]
            [(field? there) (append (if (worked-out? there) (list (cons (field-id there) #t)) '()) (if (pair? (cdr names)) (loop (cdr names) (field-to there)) '()))]
            [else (if (pair? (cdr names)) (loop (cdr names) (thing-id there)) '())])))
  (define table (store-value s (field-id f) 'table))
  (define (of-pieces pieces) (define read (parse-formula (formula->text s pieces))) (if (wrong? read) '() (append-map (lambda (p) (through-formula (reverse (map name-at-name p)) table)) (formula-paths read))))
  (once s (list 'goes-by (field-id f))
    (if (equal? "formula" (field-type f))
        (of-pieces (field-formula f))
        (for*/list ([way (in-list (rule-ways f))] [c (in-list way)] [x (in-list (if (ref? c) (if (equal? "rule" (store-value s (ref-what c) 'type)) (list (cons (ref-what c) (or (ref-not? c) (equal? "no" (ref-quantifier c))))) '()) (of-pieces c)))]) x))))
(define (reached s id)          ; every worked out field that this one goes by, itself only if it does
  (once s (list 'reached id)
    (let loop ([left (map car (goes-by* s id))] [seen (hash)])
      (cond [(null? left) seen] [(hash-ref seen (car left) #f) (loop (cdr left) seen)] [else (loop (append (map car (goes-by* s (car left))) (cdr left)) (hash-set seen (car left) #t))]))))
(define (goes-by* s id) (define t (store-thing s id)) (if t (goes-by s (thing->field t)) '()))
;; Those that go by each other are settled together
(define (together s id) (cons id (filter (lambda (o) (and (not (equal? o id)) (hash-ref (reached s o) id #f))) (hash-keys (reached s id)))))
(define (rule-problem s f)
  (define id (field-id f))
  (define (label id) (store-value s id 'label))
  (once s (list 'problem id)
    (cond
      [(null? (rule-ways f)) (let ([read (text->rule s (store-value s id 'table) (rule->text s (field-formula f)))]) (if (wrong? read) (wrong-words read) "This rule can't be read."))]
      [(for*/or ([way (in-list (rule-ways f))] [c (in-list way)]) (and (ref? c) (not (and (store-thing s (ref-what c)) (or (not (ref-via c)) (store-thing s (ref-via c))))))) (format "~a goes by a field that was removed." (field-label f))]
      [else
       (define group (together s id))
       (for*/or ([from (in-list group)] [edge (in-list (goes-by* s from))] #:when (and (cdr edge) (member (car edge) group)))
         (if (equal? from (car edge))
             (format "~a would go by its own opposite, or by a sum over itself, so there is no answer. Say it without that." (label from))
             (format "~a and ~a go by each other, and one of them needs the other to be settled first, as with \"not\", \"no\" or a formula. So there is no answer. Take one of the two out." (label from) (label (car edge)))))])))

(define (ref-records s id c) (if (ref-via c) (leads-to s id (let ([t (store-thing s (ref-via c))]) (if (eq? 'table (thing-kind t)) t (thing->field t)))) (list id)))
;; Everything that is so by the rules that are settled together with this one: a hash from (cons record field)
(define (settled s f)
  (define group (together s (field-id f)))
  (define key (list 'settled (sort group string<?)))
  (once s key
    (what-follows
     (for*/list ([g (in-list group)] [rule (in-value (thing->field (store-thing s g)))] #:when (equal? "rule" (field-type rule)) [r (in-list (table-records s (store-value s g 'table)))])
       (define id (thing-id r))
       (cons (cons id g)
             ;; a way that fails already asks for something that is never so, so that the numbers of the ways stay
             (for/list ([way (in-list (rule-ways rule))])
               (let loop ([left way] [open '()])
                 (cond [(null? left) (reverse open)]
                       [(and (ref? (car left)) (member (ref-what (car left)) group))
                        (define c (car left))
                        (define asked (map (lambda (r) (cons r (ref-what c))) (ref-records s id c)))
                        (cond [(null? asked) (list '())]
                              [(equal? "every" (ref-quantifier c)) (loop (cdr left) (append (map list asked) open))]
                              [else (loop (cdr left) (cons asked open))])]
                       [(way-so? s id (car left)) (loop (cdr left) open)]
                       [else (list '())]))))))))
(define (found-by s id f) (and (not (rule-problem s f)) (hash-ref (settled s f) (cons id (field-id f)) #f)))
(define (so? s id what)
  (define f (thing->field (store-thing s what)))
  (if (equal? "rule" (field-type f)) (and (found-by s id f) #t) (eq? #t (thing-field (store-thing s id) (field-key f)))))
(define (way-so? s id c)
  (cond [(ref? c)
         (define asked (ref-records s id c))
         (define (fits? r) (not (eq? (ref-not? c) (so? s r (ref-what c)))))
         (case (ref-quantifier c) [("no") (not (ormap fits? asked))] [("every") (and (pair? asked) (andmap fits? asked))] [else (ormap fits? asked)])]
        [else (define read (once s (list 'condition c) (parse-formula (formula->text s c)))) (and (not (wrong? read)) (eq? #t (how-value (reckon-read s id read))))]))
(define (concluded s id f)
  (define wrong (rule-problem s f))
  (how (field-label f) (if wrong (problem wrong) (so? s id (field-id f))) '() #f id))

;; ---- finding and sorting ----------------------------------------------------------------------------

;; wanted: from the id of a field to what was typed in its box on the empty form. A record is found when it fits all of them.
(define (find-records s records wanted)
  (define asked
    (for*/list ([(id t) (in-hash wanted)] #:unless (string=? "" (string-trim t)) [thing (in-value (store-thing s id))] #:when thing) (cons (thing->field thing) (string-trim t))))
  (filter (lambda (r) (andmap (lambda (a) (fits? s r (car a) (cdr a))) asked)) records))
;; =  nothing there    *  anything there    <5  >5  2..5  by size, dates and texts too    otherwise every word is in it, in any case
(define (fits? s r f wanted)
  (define text (record-text s r f))
  (define (number-of t) (and (member (field-type f) '("number" "formula")) (plain-number t)))
  (define (before? a b) (let ([x (number-of a)] [y (number-of b)]) (if (and x y) (< x y) (string-ci<? a b))))
  (match wanted
    ["=" (string=? text "")]
    ["*" (not (string=? text ""))]
    [(regexp #px"^<\\s*(.+)$" (list _ t)) (and (not (string=? text "")) (before? text t))]
    [(regexp #px"^>\\s*(.+)$" (list _ t)) (and (not (string=? text "")) (before? t text))]
    [(regexp #px"^(.+?)\\s*\\.\\.\\s*(.+)$" (list _ low high)) (and (not (string=? text "")) (not (before? text low)) (not (before? high text)))]
    [_ (define in (string-foldcase text)) (andmap (lambda (w) (string-contains? in w)) (string-split (string-foldcase wanted)))]))

(define (sort-records s records f)
  (define ((key r)) (record-text s r f))
  (define (order-of r) (if (equal? "choice" (field-type f)) (or (index-of (field-choices f) (record-text s r f)) +inf.0) #f))
  (define (before? a b)
    (define-values (x y) (values ((key a)) ((key b))))
    (define-values (m n) (values (order-of a) (order-of b)))
    (cond [(string=? x y) #f] [(string=? x "") #f] [(string=? y "") #t]
          [(and m n (not (= m n))) (< m n)]
          [else (let ([p (plain-number x)] [q (plain-number y)]) (if (and p q (member (field-type f) '("number" "formula"))) (< p q) (string-ci<? x y)))]))
  (sort records before?))
;; The records by what is in one field, as the views of Notes show documents. Those with nothing there come last.
(define (categories s records f)
  (define sorted (sort-records s records f))
  (define groups (group-by (lambda (r) (record-text s r f)) sorted))
  (for/list ([g (in-list groups)])
    (define words (record-text s (first g) f))
    (cons (if (string=? words "") (format "No ~a" (string-downcase (field-label f))) words) g)))

;; ---- changing the form ------------------------------------------------------------------------------

(define (free-row s layout) (for/fold ([n 0]) ([p (in-list (layout-parts s layout))]) (max n (+ (part-row p) (part-lines p)))))
(define (part-of s id) (findf (lambda (p) (equal? id (part-id p))) (layout-parts s (store-value s id 'layout))))
(define (over? a b)
  (and (< (part-row a) (+ (part-row b) (part-lines b))) (< (part-row b) (+ (part-row a) (part-lines a)))
       (< (part-column a) (+ (part-column b) (part-width b))) (< (part-column b) (+ (part-column a) (part-width a)))))
;; The box goes there, within the form. If it would lie on another, all boxes from that row on go down to make room.
(define (place-part s id row column)
  (define p (part-of s id))
  (define there (struct-copy part p [row (max 0 row)] [column (max 0 (min column (- grid-columns (part-width p))))]))
  (settle s p there))
(define (size-part s id width lines)
  (define p (part-of s id))
  (settle s p (struct-copy part p [width (max 2 (min width (- grid-columns (part-column p))))] [lines (max 1 (min lines 8))])))
(define (settle s p there)
  (define others (remove p (layout-parts s (store-value s (part-id p) 'layout))))
  (define moved (set-place s there))
  (cond [(ormap (lambda (o) (over? there o)) others)
         (define top (part-row there))
         (define hit (apply min (map part-row (filter (lambda (o) (over? there o)) others))))
         (define down (- (+ top (part-lines there)) hit))
         (for/fold ([s moved]) ([o (in-list others)] #:when (>= (part-row o) hit)) (set-field s (part-id o) 'row (+ (part-row o) down)))]
        [else moved]))
(define (set-place s p)
  (for/fold ([s s]) ([k '(row column width lines)] [v (list (part-row p) (part-column p) (part-width p) (part-lines p))]) (set-field s (part-id p) k v)))
