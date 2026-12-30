#lang racket/base
;; Rows from another program (comma, semicolon or tab between them, as CSV files have) into a table. A plan says what would come of each
;; column, and the person changes it or says yes. Names of records that are there already become links to them.
(require racket/contract/base racket/list racket/string "../base/store.rkt" "../records/model.rkt" "making.rkt")
(provide
 (contract-out
  [struct incoming ([label string?] [kind string?] [to (or/c #f string?)] [field (or/c #f string?)])]      ; field: of the table that it goes into, when it has one
  [struct plan ([table (or/c #f string?)] [name string?] [columns (listof incoming?)] [rows (listof (listof string?))])]
  [text->rows (-> string? (listof (listof string?)))]
  [plan-import (-> store? string? (listof (listof string?)) (or/c plan? string?))]
  [run-import (-> store? plan? store?)]
  [guess-kind (->* (store? string? (listof string?)) ((or/c #f string?)) (values string? (or/c #f string?)))]))

(struct incoming (label kind to field) #:transparent)
(struct plan (table name columns rows) #:transparent)

;; A quoted part may hold separators and ends of lines, and "" stands for one "
(define (text->rows t)
  (define text (string-replace (string-replace (if (string-prefix? t "\uFEFF") (substring t 1) t) "\r\n" "\n") "\r" "\n"))
  (define first-line (car (string-split (string-append text "\n") "\n" #:trim? #f)))
  (define mark (argmax (lambda (c) (for/sum ([x (in-string first-line)]) (if (char=? x c) 1 0))) '(#\, #\; #\tab)))
  (define end (string-length text))
  (define-values (rows row)
    (let loop ([i 0] [cell '()] [row '()] [rows '()] [quoted? #f])
      (define (done) (cons (list->string (reverse cell)) row))
      (cond
        [(= i end) (values rows (if (and (null? cell) (null? row)) #f (done)))]
        [else
         (define c (string-ref text i))
         (cond
           [quoted?
            (cond [(not (char=? c #\")) (loop (add1 i) (cons c cell) row rows #t)]
                  [(and (< (add1 i) end) (char=? #\" (string-ref text (add1 i)))) (loop (+ i 2) (cons #\" cell) row rows #t)]
                  [else (loop (add1 i) cell row rows #f)])]
           [(and (char=? c #\") (null? cell)) (loop (add1 i) cell row rows #t)]
           [(char=? c mark) (loop (add1 i) '() (done) rows #f)]
           [(char=? c #\newline) (loop (add1 i) '() '() (cons (done) rows) #f)]
           [else (loop (add1 i) (cons c cell) row rows #f)])])))
  (define all (map (lambda (r) (map string-trim (reverse r))) (reverse (if row (cons row rows) rows))))
  (filter (lambda (r) (ormap (lambda (c) (not (string=? c ""))) r)) all))

;; ---- what each column is ----------------------------------------------------------------------------

(define (number-words t) (let ([m (regexp-match #px"^[$€£]?\\s*(-?\\d+(?:,\\d{3})*(?:\\.\\d+)?)$" t)]) (and m (not (regexp-match? #px"^-?0\\d" (second m))) (string-replace (second m) "," ""))))
(define (guess-kind s label values-of [not-this #f])
  (define there (filter (lambda (v) (not (string=? v ""))) values-of))
  (define names (remove-duplicates (map string-downcase there)))
  (define day (field "" 'x "" "date" '() #f '()))
  (define (all? ok?) (and (pair? there) (andmap ok? there)))
  ;; a table that has most of the names, or is called as the column is
  (define (goes-with? t)
    (define n (string-downcase (thing-field t 'name)))
    (define l (string-downcase label))
    (or (string=? n l) (string=? n (string-append l "s"))
        (let ([titles (for/hash ([r (in-list (table-records s (thing-id t)))]) (values (string-downcase (record-title s (thing-id r))) #t))])
          (and (>= (length names) 2) (>= (* 2 (count (lambda (x) (hash-ref titles x #f)) names)) (length names))))))
  (cond
    [(all? number-words) (values "number" #f)]
    [(all? (lambda (v) (not (text-problem day v)))) (values "date" #f)]
    [(all? (lambda (v) (member (string-downcase v) '("yes" "no")))) (values "yes-no" #f)]
    [(findf goes-with? (filter (lambda (t) (not (equal? not-this (thing-id t)))) (tables s))) => (lambda (t) (values "link" (thing-id t)))]
    [(ormap (lambda (v) (or (> (string-length v) 60) (string-contains? v "\n"))) there) (values "long" #f)]
    [(and (<= 2 (length names) 5) (>= (length there) (* 3 (length names)))) (values "choice" #f)]
    [else (values "text" #f)]))

;; Rows whose first line names fields of a table go into that table, and others into a new one
(define (plan-import s name rows)
  (cond
    [(or (null? rows) (null? (cdr rows))) "There is nothing to take in: a first line with names is needed, and lines below it."]
    [else
     (define labels (for/list ([l (in-list (first rows))] [i (in-naturals 1)]) (if (string=? l "") (format "Column ~a" i) l)))
     (define (known t) (count (lambda (l) (field-called s (thing-id t) l)) labels))
     (define best (and (pair? (tables s)) (argmax known (tables s))))
     (define table (and best (>= (* 2 (known best)) (length labels)) (field-called s (thing-id best) (first labels)) (thing-id best)))
     (define body (for/list ([r (in-list (cdr rows))]) (for/list ([i (in-range (length labels))]) (if (< i (length r)) (list-ref r i) ""))))
     (plan table (if table (table-name s table) name)
           (for/list ([l (in-list labels)] [i (in-naturals)])
             (define f (and table (field-called s table l)))
             (cond [f (incoming (field-label f) (field-type f) (field-to f) (field-id f))]
                   [else (define-values (kind to) (if (zero? i) (values "text" #f) (guess-kind s l (map (lambda (r) (list-ref r i)) body) table))) (incoming l kind to #f)]))
           body)]))

(define (run-import s p)
  (define-values (s1 table) (if (plan-table p) (values s (plan-table p)) (new-table s (plan-name p))))
  (define first-field (title-field s1 table))
  (define-values (s2 fields)
    (for/fold ([s s1] [fields '()] #:result (values s (reverse fields))) ([c (in-list (plan-columns p))] [i (in-naturals)])
      (cond [(incoming-field c) (values s (cons (incoming-field c) fields))]
            [(and (zero? i) (not (plan-table p))) (values (set-field s (field-id first-field) 'label (incoming-label c)) (cons (field-id first-field) fields))]
            [else
             (define list-of (if (equal? "choice" (incoming-kind c)) (remove-duplicates (filter (lambda (v) (not (string=? v ""))) (map (lambda (r) (list-ref r i)) (plan-rows p)))) '()))
             (define-values (s1 id) (new-field s table (incoming-label c) (incoming-kind c) #:to (incoming-to c) #:choices list-of))
             (values s1 (cons id fields))])))
  (define now (for/list ([id (in-list fields)]) (field-of s2 id)))
  (for/fold ([s s2]) ([r (in-list (plan-rows p))])
    (define-values (s1 id) (add-record s table))
    (for/fold ([s s1]) ([v (in-list r)] [f (in-list now)] #:unless (string=? v ""))
      (put-text s id f (if (equal? "number" (field-type f)) (or (number-words v) v) v)))))
