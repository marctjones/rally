#lang racket/base
;; The records of a table as work for a week (plan.rkt). Which are to be planned and which come first are said as rules are (rules.rkt), and the
;; plan is a date in a field of each record.
(require racket/contract/base racket/list racket/string "../base/things.rkt" "../base/formula.rkt" "model.rkt" "making.rkt" "plan.rkt")
(provide
 (contract-out
  [struct wish ([table string?] [from string?] [room string?] [which string?] [first string?] [hours string?] [none string?] [due string?] [waits string?] [into string?])]
  [struct week ([jobs (listof job?)] [days (listof string?)] [room rational?] [notes (listof string?)])]
  [wish->week (-> things? wish? (or/c string? week?))]                       ; or what is wrong with it
  [write-plan (-> things? wish? week? (listof (cons/c any/c exact-nonnegative-integer?)) things?)]))

;; All as a person writes it. from: the first day. room: hours in a day. which, first: rules, and first may be empty. none: the hours of one that says
;; none. hours, due, waits, into: names of fields; due and waits may be empty.
(struct wish (table from room which first hours none due waits into) #:transparent)
(struct week (jobs days room notes) #:transparent)

(define monday (date->days "2027-03-15"))
(define (working-days from) (for/list ([n (in-range (date->days from) (+ 7 (date->days from)))] #:when (< (modulo (- n monday) 7) 5)) (days->date n)))

(define (wish->week s w)
  (define table (wish-table w))
  (define (bad f . more) (raise (apply format f more)))
  (define (field name kinds what)
    (define f (field-called s table name))
    (cond [(string=? "" (string-trim name)) #f]
          [(not f) (bad "~a has no field called ~a." (table-name s table) name)]
          [(member (field-type f) kinds) f]
          [else (bad "~a is no ~a." (field-label f) what)]))
  (define (number text what) (define n (string->number (string-trim text) 10 'number-or-false 'decimal-as-exact)) (if (and (rational? n) (positive? n)) n (bad "~a needs a number above 0." what)))
  (define (those rule)
    (define wrong (rule-wrong s table "What is asked here" rule))
    (when wrong (raise (string-replace wrong ", What is asked here." ".")))
    (define-values (with id) (add-field s table "What is asked here" "rule" #:formula rule))
    (for/hash ([r (in-list (table-records with table))] #:when (so? with (thing-id r) id)) (values (thing-id r) #t)))
  (with-handlers ([string? values])
    (unless (date->days (wish-from w)) (bad "The first day is needed as 2027-03-15."))
    (define days (working-days (wish-from w)))
    (define room (number (wish-room w) "A day"))
    (define none (number (wish-none w) "Work without hours"))
    (define hours (or (field (wish-hours w) '("number" "formula") "number") (bad "Say which field has the hours.")))
    (define due (field (wish-due w) '("date" "formula") "date"))
    (define waits (field (wish-waits w) '("link") "link to another record"))
    (define into (field-called s table (wish-into w)))
    (when (string=? "" (string-trim (wish-into w))) (bad "Say in which field the day goes."))
    (when (and into (not (equal? "date" (field-type into)))) (bad "~a is no date." (field-label into)))
    (when (and waits (not (equal? table (field-to waits)))) (bad "~a leads to another table." (field-label waits)))
    (define chosen (those (wish-which w)))
    (define early (if (string=? "" (string-trim (wish-first w))) (hash) (those (wish-first w))))
    (define rs (filter (lambda (r) (hash-ref chosen (thing-id r) #f)) (table-records s table)))
    (define (value r f) (how-value (reckon s (thing-id r) (name->text (field-label f)))))
    (define (name r) (record-title s (thing-id r)))
    (define (hours-of r) (define v (value r hours)) (and (rational? v) (>= v 0) v))
    (define (day-of r) (define v (and due (value r due))) (and v (date->days v)))
    (define late (filter (lambda (r) (define d (day-of r)) (and d (< d (date->days (first days))))) rs))
    (define unknown (filter (lambda (r) (not (hours-of r))) rs))
    (define (jobs-of r)
      (define d (day-of r))
      ;; one that is late already is not held to its day: it could only make the plan impossible
      (define last-day (if (or (not d) (memq r late)) (sub1 (length days)) (sub1 (count (lambda (x) (<= (date->days x) d)) days))))
      (job (thing-id r) (name r) (or (hours-of r) none) last-day (if waits (leads-to s (thing-id r) waits) '()) (hash-ref early (thing-id r) #f)))
    (when (null? rs) (bad "No record is to be planned."))
    (week (map jobs-of rs) days room
          (append (if (null? unknown) '() (list (format "~a without hours counted as ~a: ~a." (length unknown) (number->words none) (string-join (map name unknown) ", "))))
                  (if (null? late) '() (list (format "Late already, so not held to the day: ~a." (string-join (map name late) ", "))))))))

(define (write-plan s w k placed)
  (define table (wish-table w))
  (define-values (s1 _) (if (field-called s table (wish-into w)) (values s #f) (new-field s table (string-trim (wish-into w)) "date" #:width 5)))
  (define f (field-called s1 table (wish-into w)))
  (for/fold ([s s1]) ([p (in-list placed)]) (put-text s (car p) f (list-ref (week-days k) (cdr p)))))
