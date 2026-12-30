#lang racket/base
;; What the stand-in for an assistant notices in a file. It counts and compares, and calls no service; a model that comes in by the same
;; door can propose whatever changes.rkt can do. Each suggestion has a reason that a person can check.
(require racket/contract/base racket/list racket/string "../base/store.rkt" "../records/model.rkt" "making.rkt" "changes.rkt")
(provide (contract-out [notice (-> store? (listof suggestion?))]))

(define assistant "The assistant")
(define (notice s) (append (spellings s) (sums s) (tables-in-fields s)))

;; Values of a field that is typed as text, each with how often
(define (typed s f table)
  (define said (filter (lambda (t) (not (string=? t ""))) (map (lambda (r) (record-text s r f)) (table-records s table))))
  (sort (for/list ([g (in-list (group-by values said))]) (cons (first g) (length g))) (lambda (a b) (or (> (cdr a) (cdr b)) (and (= (cdr a) (cdr b)) (string<? (car a) (car b)))))))
(define (each-field s kind proc)
  (append* (for*/list ([t (in-list (tables s))] [f (in-list (table-fields s (thing-id t)))] #:when (equal? kind (field-type f)) #:unless (equal? f (title-field s (thing-id t)))) (proc (thing-id t) f))))

(define (one-letter-apart? a b)
  (define-values (x y) (if (<= (string-length a) (string-length b)) (values a b) (values b a)))
  (define n (string-length x))
  (define same (or (for/first ([i (in-range n)] #:unless (char=? (string-ref x i) (string-ref y i))) i) n))
  (cond [(= n (string-length y)) (string=? (substring x (min n (add1 same))) (substring y (min n (add1 same))))]
        [(= (add1 n) (string-length y)) (string=? (substring x same) (substring y (add1 same)))]
        [else #f]))
(define (spellings s)
  (each-field s "text"
    (lambda (table f)
      (define all (typed s f table))
      (for*/list ([rare (in-list all)] #:when (and (= 1 (cdr rare)) (>= (string-length (car rare)) 5))
                  [often (in-value (findf (lambda (c) (and (> (cdr c) 1) (or (string-ci=? (car c) (car rare)) (one-letter-apart? (car c) (car rare))))) all))] #:when often)
        (define r (findf (lambda (r) (equal? (car rare) (record-text s r f))) (table-records s table)))
        (suggestion (format "Write ~a as ~a" (car rare) (car often))
                    (format "~a is ~a in ~a records, and ~a in one. That looks like a slip." (field-label f) (car often) (cdr often) (car rare))
                    assistant
                    (list (hasheq 'do "set" 'table (table-name s table) 'record (record-title s (thing-id r)) 'field (field-label f) 'value (car often))))))))
;; Records that lead to others and have a number, with nothing that adds it up
(define (sums s)
  (for*/list ([t (in-list (tables s))] [link (in-list (table-fields s (thing-id t)))] #:when (and (equal? "link" (field-type link)) (field-to link) (store-thing s (field-to link)))
              [f (in-list (table-fields s (thing-id t)))] #:when (equal? "number" (field-type f))
              [to (in-value (field-to link))]
              [formula (in-value (format "sum of ~a of ~a" (field-label f) (thing-field t 'name)))]
              #:unless (regexp-match? #rx"(?i:rate)" (field-label f))
              #:unless (or (ormap (lambda (g) (and (equal? "formula" (field-type g)) (string-ci=? formula (formula->text s (field-formula g))))) (table-fields s to)) (field-called s to (format "~a in all" (field-label f)))))
    (suggestion (format "Add up ~a for each of the ~a" (string-downcase (field-label f)) (string-downcase (table-name s to)))
                (format "Each of the ~a has ~a that lead to it, and nothing adds up their ~a." (string-downcase (table-name s to)) (string-downcase (thing-field t 'name)) (string-downcase (field-label f)))
                assistant (list (hasheq 'do "add field" 'table (table-name s to) 'field (format "~a in all" (field-label f)) 'formula formula)))))
(define (tables-in-fields s)
  (each-field s "text"
    (lambda (table f)
      (define all (typed s f table))
      (define times (apply + (map cdr all)))
      (define name (let ([l (field-label f)]) (if (string-suffix? l "s") l (string-append l "s"))))
      (if (and (>= times 6) (>= times (* 5/2 (length all))) (not (table-called s name)))
          (list (suggestion (format "Make ~a a table of its own" (string-downcase name))
                            (format "~a names stand in ~a records of ~a. As a table, each is written once and can have an address, and it shows all that belongs to it." (length all) times (table-name s table))
                            assistant (list (hasheq 'do "table from field" 'table (table-name s table) 'field (field-label f) 'name name))))
          '()))))
