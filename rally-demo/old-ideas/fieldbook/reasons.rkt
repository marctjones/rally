#lang racket/base
;; Why something is so by the rules, why it is not, and what would make it so.
;;
;; The reasons follow the way by which it was found. What was found later is never a reason for what was found before, so no reason goes round in a
;; circle. What would make it so is looked for backwards, from what is wanted to what was typed, and nothing is offered before the rules
;; themselves have come to the wanted answer with it.
(require racket/contract/base racket/list racket/match racket/string "../base/things.rkt" "../base/formula.rkt" "model.rkt" "rules.rkt" "backwards.rkt")
(provide
 (contract-out
  [struct reason ([words string?] [so? boolean?] [now (or/c #f string?)] [about (or/c #f string?)] [parts (listof reason?)])]
  [why (-> things? string? field? reason?)]
  [struct change ([record string?] [field field?] [value any/c])]
  [remedies (-> things? string? field? boolean? (listof (listof change?)))]          ; each a list of changes that belong together
  [make-changes (-> things? (listof change?) things?)]
  [changes->words (->* (things? (listof change?)) (#:done? any/c) (listof string?))]))

;; words: what is asked. now: what there is instead, or that settles it. about: the record that it is about, to go there
(struct reason (words so? now about parts) #:transparent)
(define deepest 5)
(define most-shown 4)

(define (field-with s id) (define t (store-thing s id)) (findf (lambda (f) (equal? id (field-id f))) (table-fields s (thing-field t 'table))))
(define (why s id f) (why-so s id f '()))
(define (why-so s id f under)
  (define key (cons id (field-id f)))
  (define by (and (not (rule-problem s f)) (found-by s id f)))
  (define ways (rule-ways f))
  (define (told way) (map (lambda (c) (why-condition s id c (cons key under))) way))
  (define parts
    (cond [(or (member key under) (> (length under) deepest) (rule-problem s f)) '()]
          [by (told (list-ref ways (car by)))]
          [(= 1 (length ways)) (told (first ways))]
          [else (for/list ([way (in-list ways)]) (if (= 1 (length way)) (first (told way)) (reason (string-join (map (lambda (c) (condition->text s c)) way) " and ") #f #f #f (told way))))]))
  (reason (field-label f) (and by #t) (rule-problem s f) id parts))

(define (why-condition s id c under)
  (define holds? (way-so? s id c))
  (define words (condition->text s c))
  (cond
    [(not (ref? c)) (reason words holds? (values-in s id (formula->text s c)) #f '())]
    [else
     (define f (field-with s (ref-what c)))
     (define rule? (equal? "rule" (field-type f)))
     (define asked (ref-records s id c))
     (define (parts-of r) (if rule? (reason-parts (why-so s r f under)) '()))
     (define (fits? r) (not (eq? (ref-not? c) (so? s r (ref-what c)))))
     (define (place r) (let ([x (and rule? (found-by s r f))]) (if x (cdr x) 0)))
     (define (one r) (reason (record-title s r) (so? s r (ref-what c)) #f r (parts-of r)))
     (define table (and (ref-via c) (let ([t (store-thing s (ref-via c))]) (thing-field t (if (eq? 'table (thing-kind t)) 'name 'label)))))
     (case (ref-quantifier c)
       [("the")
        (cond [(null? asked) (reason words holds? (format "~a is empty" table) #f '())]
              [else (reason words holds? (and (ref-via c) (format "~a is ~a" table (record-title s (first asked)))) (and (ref-via c) (first asked)) (parts-of (first asked)))])]
       [else
        ;; the ones that settle it: one for `any`, one against `no`, and those that spoil `every`
        (define-values (telling others) (partition (if (equal? "every" (ref-quantifier c)) (lambda (r) (not (fits? r))) fits?) asked))
        (define shown (cond [(null? asked) '()] [(null? telling) others] [(equal? "every" (ref-quantifier c)) telling] [else (list (argmin place telling))]))
        (reason words holds?
                (cond [(null? asked) (format "There are no ~a" table)] [(null? telling) (if (equal? "every" (ref-quantifier c)) (format "All ~a are" (length asked)) (format "None of the ~a is" (length asked)))] [else #f])
                #f (map one (take shown (min most-shown (length shown)))))])]))

;; What the names in a condition stand for at present
(define (values-in s id text)
  (define read (parse-formula text))
  (define said
    (if (wrong? read) '()
        (remove-duplicates
         (for/list ([p (in-list (formula-paths read))])
           (define path (string-join (map (lambda (n) (name->text (name-at-name n))) p) " of "))
           (define v (how-value (reckon s id path)))
           (format "~a is ~a" path (cond [(problem? v) (problem-words v)] [(eq? v 'empty) "empty"] [(boolean? v) (if v "yes" "no")] [else (value->words v)]))))))
  (and (pair? said) (string-join said ", ")))

;; ---- what would make it so --------------------------------------------------------------------------

(struct change (record field value) #:transparent)
(define (make-changes s cs) (for/fold ([s s]) ([c (in-list cs)]) (set-field s (change-record c) (field-key (change-field c)) (change-value c))))
(define (changes->words s cs #:done? [done? #f])
  (define after (make-changes s cs))
  (for/list ([c (in-list cs)])
    (define f (change-field c))
    (define-values (old new) (values (record-text s (store-thing s (change-record c)) f) (record-text after (store-thing after (change-record c)) f)))
    (format "~a of ~a ~a ~a~a" (field-label f) (record-title s (change-record c)) (if done? "is" "becomes") (if (string=? new "") "empty" new) (cond [(string=? old "") ""] [done? (format " and was ~a" old)] [else (format ", and is ~a now" old)]))))

;; A list of ways, each a list of changes. One of them, or all of them together
(define most-ways 24)
(define most-changes 4)
(define (some xs) (define l (remove-duplicates xs)) (take l (min most-ways (length l))))
(define (all-of options)
  (for/fold ([done '(())]) ([o (in-list options)])
    (some (for*/list ([a (in-list done)] [b (in-list o)] [both (in-value (remove-duplicates (append a b)))]
                      #:when (and (<= (length both) most-changes) (not (check-duplicates both #:key (lambda (c) (cons (change-record c) (field-id (change-field c))))))))
            both))))

(define most-offered 6)
(define (remedies s id f want?)
  (define candidates (if (or (rule-problem s f) (eq? want? (so? s id (field-id f)))) '() (to-be s id f want? '())))
  (define (does? cs) (eq? want? (so? (make-changes s cs) id (field-id f))))
  ;; one change may bring about what another was for
  (define (needed cs) (for/fold ([cs cs]) ([c (in-list cs)]) (define less (remove c cs)) (if (and (pair? less) (does? less)) less cs)))
  (for/fold ([good '()] #:result (reverse good)) ([cs (in-list (sort candidates < #:key length))] #:unless (null? cs))
    (cond [(= most-offered (length good)) good]
          [(ormap (lambda (g) (andmap (lambda (c) (member c cs)) g)) good) good]             ; more than is needed
          [(does? cs) (define least (needed cs)) (if (member least good) good (cons least good))]
          [else good])))

(define (to-be s id f want? under)
  (define key (cons id (field-id f)))
  (define deeper (cons key under))
  (define (yes way) (all-of (for/list ([c (in-list way)] #:unless (way-so? s id c)) (condition-to-be s id c #t deeper))))
  (define (no way) (append* (for/list ([c (in-list way)]) (condition-to-be s id c #f deeper))))
  (cond [(equal? "yes-no" (field-type f)) (if (eq? want? (so? s id (field-id f))) '(()) (list (list (change id f want?))))]
        [(rule-problem s f) '()]
        [(eq? want? (so? s id (field-id f))) '(())]
        [(or (member key under) (> (length under) deepest)) (if want? '() '(()))]           ; what only held itself up falls with the rest
        [want? (some (append-map yes (rule-ways f)))]
        [else (all-of (for/list ([way (in-list (rule-ways f))] #:when (andmap (lambda (c) (way-so? s id c)) way)) (some (no way))))]))

(define (condition-to-be s id c want? under)
  (cond
    [(eq? want? (way-so? s id c)) '(())]
    [(ref? c)
     (define f (field-with s (ref-what c)))
     (define asked (ref-records s id c))
     (define (one r fits?) (to-be s r f (not (eq? fits? (ref-not? c))) under))
     (define (each fits?) (all-of (map (lambda (r) (one r fits?)) asked)))
     (define (any fits?) (some (append-map (lambda (r) (one r fits?)) asked)))
     (cond [(null? asked) '()]
           [else (case (ref-quantifier c) [("no") (if want? (each #f) (any #t))] [("every") (if want? (each #t) (any #f))] [else (if want? (any #t) (each #f))])])]
    [else (formula-to-be s id (formula->text s c) want?)]))

;; The one field of one record that a name stands for, as Town of Customer, when a person typed it
(define (typed-field s id text)
  (define read (parse-formula text))
  (define paths (if (wrong? read) '() (formula-paths read)))
  (define path (and (= 1 (length paths)) (first paths)))
  (and path (string=? (string-join (map (lambda (n) (name->text (name-at-name n))) path) " of ") (string-trim text))
       (let loop ([names (reverse (map name-at-name path))] [id id])
         (define there (named-from s id (car names)))
         (cond [(and there (null? (cdr names))) (and (field? there) (not (worked-out? there)) (cons id there))]
               [there (define ids (leads-to s id there)) (and (= 1 (length ids)) (loop (cdr names) (first ids)))]
               [else #f]))))

(define opposite '(("=" . "<>") ("<>" . "=") ("<" . ">=") (">=" . "<") (">" . "<=") ("<=" . ">")))
(define turned '(("=" . "=") ("<>" . "<>") ("<" . ">") (">=" . "<=") (">" . "<") ("<=" . ">=")))
(define (formula-to-be s id text want?)
  (define c (comparison text))
  (define bare (regexp-replace #px"^(?i:not)\\s+" text ""))
  (define flag (and (not c) (typed-field s id bare)))
  (cond
    [(and flag (equal? "yes-no" (field-type (cdr flag)))) (list (list (change (car flag) (cdr flag) (not (eq? #t (thing-field (store-thing s (car flag)) (field-key (cdr flag))))))))]
    [(not c) '()]
    [else
     (match-define (list a sign b) c)
     (define wanted (if want? sign (cdr (assoc sign opposite))))
     (some (append (side-to-be s id a wanted b) (side-to-be s id b (cdr (assoc wanted turned)) a)))]))
;; a gives way, so that `a sign b` is so
(define (side-to-be s id a sign b)
  (define there (typed-field s id a))
  (define f (and there (cdr there)))
  (define goal (if (string-ci=? b "empty") 'empty (how-value (reckon s id b))))
  (define (put v) (list (list (change (car there) f v))))
  (define (number v) (cond [(rational? v) v] [(date->days v) => values] [else #f]))
  (define goals          ; the nearest that will do: a day or a whole number on, and a hundredth where that is not enough
    (let ([n (number goal)])
      (cond [(not n) '()]
            [(member sign '("=" "<=" ">=")) (list n)]
            [(member sign '("<")) (list (- n 1) (- n 1/100))]
            [(member sign '(">")) (list (+ n 1) (+ n 1/100))]
            [else '()])))
  (define (as-goal n) (if (string? goal) (and (integer? n) (days->date n)) n))
  (cond
    [(regexp-match? #px"^(?:\"[^\"]*\"|[\\d.]+|(?i:yes|no|empty|today))$" a) '()]
    [(and there (eq? goal 'empty)) (if (and (equal? sign "=") (not (equal? "yes-no" (field-type f)))) (put "") '())]
    [(and there (equal? "yes-no" (field-type f))) (if (boolean? goal) (put (if (equal? sign "=") goal (not goal))) '())]
    [(and there (equal? "choice" (field-type f)) (string? goal))
     (cond [(equal? sign "=") (if (member goal (field-choices f)) (put goal) '())]
           [(equal? sign "<>") (for/list ([x (in-list (field-choices f))] #:unless (string-ci=? x goal)) (list (change (car there) f x)))]
           [else '()])]
    [(and there (equal? "link" (field-type f)))
     (define name (if (item? goal) (item-name goal) goal))
     (define r (and (equal? sign "=") (string? name) (for/first ([r (in-list (table-records s (field-to f)))] #:when (string-ci=? name (record-title s (thing-id r)))) (thing-id r))))
     (if r (put r) '())]
    [(and there (equal? "date" (field-type f))) (define day (and (string? goal) (pair? goals) (as-goal (first goals)))) (if day (put day) '())]
    [(and there (equal? "number" (field-type f)) (rational? goal) (pair? goals)) (put (let ([n (first goals)]) (if (integer? n) n (exact->inexact n))))]
    [(and there (equal? "text" (field-type f))) (if (and (equal? sign "=") (string? goal)) (put goal) '())]
    [there '()]
    [(null? goals) '()]
    [else
     ;; a result, or a sum of several things: a field for the moment, of which backwards.rkt finds what gives the wanted result
     (define-values (with tried) (add-field s (record-table-id s id) "What is asked" "formula" #:formula a))
     (define t (field-with with tried))
     (or (for*/or ([n (in-list goals)] #:when (as-goal n))
           (define ways (ways-to with id t (value->words (as-goal n))))
           (define found (if (list? ways) (for/list ([w (in-list ways)] #:unless (way-refused w)) (list (change (way-record w) (way-field w) (way-value w)))) '()))
           (and (pair? found) found))
         '())]))
