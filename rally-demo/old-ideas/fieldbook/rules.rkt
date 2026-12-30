#lang racket/base
;; Rules in plain words, and what follows from them. Nothing here knows records: model.rkt does.
;;
;;   Due is before 2027-03-17 and Status is not "Done"        a line for each way in which something is so
;;   or if any Repairs is Urgent                              it may name what other rules conclude, and itself
;;
;; What it means is Datalog: from facts and rules, everything that follows and nothing else, whatever the order of the rules, and always with
;; an end. "not", "no" and "every" are asked only of what is settled already, so a conclusion can't go by its own opposite.
;;
;; Racket has a Datalog (the package datalog). It has no "not" and gives no reasons, and it compares each fact with all others: a rule that
;; goes on from record to record took it 0.6 s over 250 records and 26 s over 2,000. So what follows is worked out here, and the tests
;; hold it against that Datalog.
(require racket/contract/base racket/list racket/string)
(provide
 (contract-out
  [text->ways (-> string? (listof (listof string?)))]                  ; the ways, each a list of conditions
  [condition-parts (-> string? (or/c #f (list/c quantifier/c string? boolean? string?)))]
  [plain->formula (-> string? string?)]
  [formula->plain (-> string? string?)]
  [comparison (-> string? (or/c #f (list/c string? string? string?)))]
  [what-follows (-> (listof (cons/c any/c (listof (listof any/c)))) hash?)]))

(define quantifier/c (or/c "the" "any" "no" "every"))

;; ---- the words --------------------------------------------------------------------------------------

;; A text in pieces: what stands in quotes, brackets or parentheses is left alone, and the rest can be looked at
(define (pieces t)
  (define end (string-length t))
  (define (closing i open close)
    (let loop ([i (add1 i)] [deep 1])
      (cond [(>= i end) end]
            [(and (char=? open #\() (char=? (string-ref t i) #\")) (loop (closing i #\" #\") deep)]
            [(char=? (string-ref t i) close) (if (= deep 1) (add1 i) (loop (add1 i) (sub1 deep)))]
            [(char=? (string-ref t i) open) (loop (add1 i) (add1 deep))]
            [else (loop (add1 i) deep)])))
  (let loop ([i 0] [from 0] [done '()])
    (define (free) (if (= i from) done (cons (cons #t (substring t from i)) done)))
    (cond [(= i end) (reverse (free))]
          [(assv (string-ref t i) '((#\" . #\") (#\[ . #\]) (#\( . #\)))) => (lambda (p) (define to (closing i (car p) (cdr p))) (loop to to (cons (cons #f (substring t i to)) (free))))]
          [else (loop (add1 i) from done)])))
(define (split-at-word t word)
  (define rx (pregexp (format "(?i:(?<!\\p{L}|\\p{N}|_)~a(?!\\p{L}|\\p{N}|_))" word)))
  (define-values (now done)
    (for/fold ([now ""] [done '()]) ([p (in-list (pieces t))])
      (cond [(car p) (define parts (regexp-split rx (cdr p)))
                     (for/fold ([now (string-append now (first parts))] [done done]) ([x (in-list (rest parts))]) (values x (cons now done)))]
            [else (values (string-append now (cdr p)) done)])))
  (map (lambda (t) (string-trim (string-trim (string-trim t) "," #:left? #f))) (reverse (cons now done))))

(define (text->ways text)
  ;; the one comparison with an `or` in it
  (define t (string-append* (for/list ([p (in-list (pieces text))]) (if (car p) (regexp-replaces (cdr p) '([#px"(?i:\\bis\\s+on\\s+or\\s+before\\b)" "<="] [#px"(?i:\\bis\\s+on\\s+or\\s+after\\b)" ">="])) (cdr p)))))
  (for*/list ([line (in-list (string-split t "\n"))] #:unless (string=? "" (string-trim line))
              [way (in-list (split-at-word (regexp-replace #px"^\\s*(?i:or\\s+)?(?i:if\\s+)?" line "") "or(?:\\s+if)?"))])
    (split-at-word way "and")))

;; `any Repairs is Urgent`, `Customer is not a Regular`, `not On hold`: (which way name-is-not? what), or #f where it can only be a formula
(define (condition-parts t)
  (define name "(?:\\[[^]]+\\]|[^]\\[\"()=<>*/+&-]+?)")
  (define (one rx) (regexp-match (pregexp (format "^~a$" rx)) t))
  (cond [(one (format "(?i:(any|no|every)\\s+(~a)\\s+is\\s+(not\\s+)?(?:an?\\s+)?)(~a)" name name)) => (lambda (m) (list (string-downcase (second m)) (third m) (and (fourth m) #t) (fifth m)))]
        [(one (format "(?i:(?:its\\s+|the\\s+)?(~a)\\s+is\\s+(not\\s+)?(?:an?\\s+)?)(~a)" name name)) => (lambda (m) (list "the" (second m) (and (third m) #t) (fourth m)))]
        [(one (format "(?i:(not\\s+)?)(~a)" name)) => (lambda (m) (list "the" "" (and (second m) #t) (third m)))]
        [else #f]))

(define words->sign
  '(("is on or before" . "<=") ("is on or after" . ">=") ("is before" . "<") ("is after" . ">") ("is at least" . ">=") ("is at most" . "<=")
    ("is more than" . ">") ("is over" . ">") ("is less than" . "<") ("is under" . "<")))
(define (plain->formula t)
  (string-append*
   (for/list ([p (in-list (pieces (regexp-replace #px"^(?i:its|the)\\s+" t "")))])
     (if (car p)
         (regexp-replace* #px"(?<![\\d-])\\d{4}-\\d\\d-\\d\\d(?![\\d-])"
                          (for/fold ([t (cdr p)]) ([w (in-list words->sign)]) (regexp-replace* (pregexp (format "(?i:\\b~a\\b)" (car w))) t (cdr w)))
                          "\"&\"")
         (cdr p)))))
;; A formula that compares two things: (one sign other)
(define (comparison t)
  (define found
    (for/fold ([at 0] [found '()] #:result found) ([p (in-list (pieces t))])
      (values (+ at (string-length (cdr p)))
              (if (car p)
                  (append found (for/list ([m (in-list (regexp-match-positions* #px"<=|>=|<>|<|>|=|(?i:\\bis\\s+not\\b)|(?i:\\bis\\b)" (cdr p)))]) (cons (+ at (car m)) (+ at (cdr m)))))
                  found))))
  (and (= 1 (length found))
       (let* ([m (first found)] [sign (string-downcase (substring t (car m) (cdr m)))])
         (list (string-trim (substring t 0 (car m))) (cond [(regexp-match? #rx"not" sign) "<>"] [(string=? sign "is") "="] [else sign]) (string-trim (substring t (cdr m)))))))
;; As a person would have written it, where that says the same
(define (formula->plain t)
  (define c (comparison t))
  (define plain
    (cond [(not c) t]
          [(assoc (second c) '(("<" "is before" "is under") (">" "is after" "is over") ("<=" "is on or before" "is at most") (">=" "is on or after" "is at least") ("=" "is" "is") ("<>" "is not" "is not")))
           => (lambda (w)
                (define date (regexp-match #px"^\"(\\d{4}-\\d\\d-\\d\\d)\"$" (third c)))
                (format "~a ~a ~a" (first c) ((if date second third) w) (if date (second date) (third c))))]
          [else t]))
  (define (same t) (or (comparison (plain->formula t)) t))
  (if (equal? (same plain) (same t)) plain t))

;; ---- what follows -----------------------------------------------------------------------------------

;; given: each thing that may be so, with the ways in which it is: a way is a list of conditions, and a condition a list of things of
;; which one has to be so. What was settled before is no longer in here: a condition that holds is left out, and a way that fails too.
;;
;; -> from each thing that is so to (cons the number of its first way, its place in the order in which they were found). A thing is
;; only found after what its way needs, so nothing is a reason for itself.
(define (what-follows given)
  (define left (make-hash))                 ; (cons thing number) -> how many conditions are still open
  (define waiting (make-hash))              ; a thing -> the conditions that ask for it, as (list thing number condition)
  (define met (make-hash))
  (define found (make-hash))
  (define next '()) (define now '())
  (define (so! thing number) (unless (hash-ref found thing #f) (hash-set! found thing (cons number (hash-count found))) (set! next (cons thing next))))
  (for* ([g (in-list given)] [(way number) (in-indexed (cdr g))])
    (hash-set! left (cons (car g) number) (length way))
    (for* ([(any-of i) (in-indexed way)] [x (in-list any-of)]) (hash-update! waiting x (lambda (l) (cons (list (car g) number i) l)) '())))
  (for* ([g (in-list given)] [(way number) (in-indexed (cdr g))] #:when (null? way)) (so! (car g) number))
  (let loop ()
    (set! now (reverse next)) (set! next '())
    (unless (null? now)
      (for* ([x (in-list now)] [w (in-list (hash-ref waiting x '()))] #:unless (hash-ref met w #f))
        (hash-set! met w #t)
        (define way (cons (first w) (second w)))
        (hash-update! left way sub1)
        (when (zero? (hash-ref left way)) (so! (first w) (second w))))
      (loop)))
  found)
(define (in-indexed l) (in-parallel l (in-naturals)))
