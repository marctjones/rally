#lang racket/base
;; A question asked with cards: some fields are filled in, the others are blank, and the cards that match fill the blanks. The same question card
;; finds a customer's repairs and a repair's customer, since no field is the one that is asked for. One blank can stand on two cards, and that
;; joins them. Query by Example (Moshe Zloof, IBM, 1975) asked so with tables, and Prolog with patterns; here nobody writes a variable.
;;
;;   wanted     one question card: a kind of card, and what is written in its fields: waiting    > 100    < today    not empty    not Oak
;;              none?: that there is no such card, as in "customers without a repair"
;;   links      pairs of places (wanted's id . field's id) which hold the same blank
;;
;; Plain matching, with an index on what is shared. Racket's datalog gives the same answers (rally-tests/rally-demo-cardstock-asking-test.rkt),
;; but takes time with the square of the number of cards, and a question needs none of its rules.
(require racket/contract/base racket/list racket/match racket/string "../base/things.rkt" "../base/formula.rkt" "model.rkt")
(provide
 (contract-out
  [struct wanted ([id exact-nonnegative-integer?] [sort id/c] [given (hash/c id/c string? #:immutable #t)] [none? boolean?])]
  [struct question ([cards (listof wanted?)] [links (listof (cons/c place/c place/c))])]
  [no-question question?]
  [most-answers exact-positive-integer?]
  [struct found ([rows (listof (hash/c exact-nonnegative-integer? id/c))] [more? boolean?] [fault (or/c #f string?)])]
  [find-answers (-> things? question? string? found?)]
  [given-trouble (-> things? thing? string? string? (or/c #f string?))]
  [question-words (-> things? question? string?)]
  ;; ---- changing a question
  [likely-link (-> things? id/c id/c (or/c #f (cons/c id/c id/c)))]
  [ask-for (-> things? question? id/c question?)]
  [without-card (-> question? exact-nonnegative-integer? question?)]
  [write-given (-> question? exact-nonnegative-integer? id/c string? question?)]
  [set-none (-> question? exact-nonnegative-integer? boolean? question?)]
  [link-place (-> question? place/c (or/c #f place/c) question?)]
  [places-for (-> things? question? place/c (listof place/c))]
  [still-asked (-> things? question? question?)]
  ;; ---- keeping one in the stack
  [keep-question (-> things? string? question? things?)]
  [kept-questions (-> things? (listof thing?))]
  [thing->question (-> things? thing? question?)])
 place/c)

(define place/c (cons/c exact-nonnegative-integer? id/c))
(struct wanted (id sort given none?) #:transparent)
(struct question (cards links) #:transparent)
(define no-question (question '() '()))
(define most-answers 500)
;; rows: for each answer, a hash of a question card's id to a card's id. fault: why it can't be answered
(struct found (rows more? fault) #:transparent)

;; ---- what is written in a field ---------------------------------------------------------------------

;; A test of a value, or the words of what is wrong
(define (read-given s f text today)
  (define words (string-trim text))
  (define type (part-type f))
  (match (regexp-match #px"^(?i:(<=|>=|<>|<|>|=|not\\b)?)\\s*(.*)$" words)
    [(list _ op rest)
     (define sign (and op (string-downcase op)))
     (define (is? v x) (cond [(and (real? v) (real? x)) (= v x)] [else (string-ci=? (value->words v) (value->words x))]))
     (cond
       [(string=? "" rest) (if (string=? "" words) (lambda (_) #t) "Something is missing after the sign.")]
       [(string-ci=? "empty" rest) (case sign [(#f "=") (lambda (v) (eq? v 'empty))] [("not" "<>") (lambda (v) (not (eq? v 'empty)))] [else "Nothing is more or less than empty."])]
       [else
        (define x (worth s rest today type))
        (define (compare less?) (lambda (v) (cond [(eq? v 'empty) #f] [(and (real? v) (real? x)) (less? v x)] [(and (date->days v) (date->days x)) => (lambda (d) (less? (date->days v) d))] [else #f])))
        (define ordered? (or (real? x) (date->days x)))
        ;; a word is looked for in a text; an amount, a day or one of a list is meant as it is
        (define (holds? v) (cond [(eq? v 'empty) #f] [(and (member type '("text" "long" "formula")) (string? x) (not (date->days x)) (not (equal? sign "="))) (string-contains? (string-foldcase (value->words v)) (string-foldcase x))] [else (is? v x)]))
        (cond
          [(problem? x) (problem-words x)]
          [(and (equal? type "number") (not (real? x))) "A number, or a sign and a number, such as > 100"]
          [(and (equal? type "date") (not (date->days x))) "A day, such as 2027-03-15 or < today"]
          [(and (equal? type "yes-no") (not (boolean? x))) "Yes or no"]
          [else
           (case sign
             [(#f "=") holds?]
             [("not" "<>") (lambda (v) (not (holds? v)))]
             [else (cond [(or (member type '("text" "long" "choice" "yes-no")) (not ordered?)) "Only an amount or a day is more or less than another."]
                         [else (compare (case sign [("<") <] [(">") >] [("<=") <=] [else >=]))])])])])]))
;; What it says, for a field of this type: a plain word, or something to work out, such as today + 7
(define (worth s t today type)
  (define number (string->number (string-replace t "," "") 10))
  (define (worked) (define f (parse-formula t)) (if (wrong? f) (problem (wrong-words f)) (with-handlers ([too-much? (lambda (_) (problem "This is too much to work out."))]) (how-value (evaluate f (make-lookup s #f today))))))
  (cond [(member type '("text" "long" "choice")) t]
        [(equal? type "yes-no") (cond [(string-ci=? t "yes") #t] [(string-ci=? t "no") #f] [else t])]
        [(and number (rational? number)) (exact number)]
        [(date->days t) t]
        [else (define v (worked)) (cond [(and (equal? type "formula") (or (problem? v) (eq? v 'empty))) t] [(or (real? v) (string? v) (problem? v)) v] [else t])]))
(define (given-trouble s f text today) (define r (read-given s f text today)) (and (string? r) r))

;; ---- matching ---------------------------------------------------------------------------------------

(define (find-answers s q today)
  (define cards (question-cards q))
  (define positive (filter (lambda (w) (not (wanted-none? w))) cards))
  (define negative (filter wanted-none? cards))
  (define values-seen (make-hash))                   ; what is in a card's field, worked out once and only where it is asked for
  (define looks (make-hash))
  (define work (box 400000))
  (define (value card f)
    (hash-ref! values-seen (cons card (thing-id f))
               (lambda () (define got ((hash-ref! looks card (lambda () (make-lookup s card today #:work work))) (name-of f) #f)) (define v (if (how? got) (how-value got) got)) (if (or (problem? v) (equal? v 'unknown)) 'empty v))))
  (define (field id) (store-thing s id))
  (define (joint card fid) (define v (value card (field fid))) (if (eq? v 'empty) #f (string-foldcase (string-trim (value->words v)))))
  (define trouble (for*/or ([w (in-list cards)] [(fid t) (in-hash (wanted-given w))]) (define r (read-given s (field fid) t today)) (and (string? r) (format "~a: ~a" (name-of (field fid)) r))))
  (define (fits w)
    (define tests (for/list ([(fid t) (in-hash (wanted-given w))] #:unless (string=? "" (string-trim t))) (cons (field fid) (read-given s (field fid) t today))))
    (for/list ([c (in-list (cards-of s (wanted-sort w)))] #:when (for/and ([t (in-list tests)]) ((cdr t) (value (thing-id c) (car t))))) (thing-id c)))
  ;; the links between one card and those that are found already, as pairs (its field . (other . field))
  (define (ties w others)
    (define ids (map wanted-id others))
    (filter-map (lambda (l) (match l [(cons (cons a f) (cons b g)) (cond [(and (= a (wanted-id w)) (memv b ids)) (cons f (cons b g))] [(and (= b (wanted-id w)) (memv a ids)) (cons g (cons a f))] [else #f])])) (question-links q)))
  ;; the cards of w that go with a row: found by the first tie, and held to the others
  (define (index-for w candidates others)
    (define ts (ties w others))
    (define same-kind (filter (lambda (o) (equal? (wanted-sort o) (wanted-sort w))) others))
    (define by (if (null? ts) #f (for/fold ([h (hash)]) ([c (in-list (reverse candidates))]) (define k (joint c (car (first ts)))) (if k (hash-update h k (lambda (l) (cons c l)) '()) h))))
    (lambda (row)
      (define (there t) (joint (hash-ref row (cadr t)) (cddr t)))
      (define near (if by (let ([k (there (first ts))]) (if k (hash-ref by k '()) '())) candidates))
      (filter (lambda (c) (and (for/and ([t (in-list (if (null? ts) '() (cdr ts)))]) (define k (there t)) (and k (equal? k (joint c (car t)))))
                               ;; two question cards of one kind mean two cards
                               (not (for/or ([o (in-list same-kind)]) (equal? c (hash-ref row (wanted-id o)))))))
              near)))
  (define (loose-none) (for/or ([w (in-list negative)]) (for/or ([l (in-list (question-links q))]) (match l [(cons (cons a _) (cons b _)) (and (memv a (map wanted-id negative)) (memv b (map wanted-id negative)) #t)]))))
  (cond
    [(null? cards) (found '() #f #f)]
    [(null? positive) (found '() #f "One card at least has to be there, so that something can be found.")]
    [trouble (found '() #f trouble)]
    [(loose-none) (found '() #f "Two cards that are not there can't share a blank.")]
    [else
     (with-handlers ([too-much? (lambda (_) (found '() #f "This is too much to work out. Fill in more."))])
       ;; from each card go on to one that shares a blank with it, so that few rows are tried
       (define order
         (let loop ([left (cdr positive)] [done (list (car positive))])
           (if (null? left) (reverse done) (let ([next (or (findf (lambda (w) (pair? (ties w done))) left) (car left))]) (loop (remq next left) (cons next done))))))
       (define steps
         (for/list ([w (in-list order)] [i (in-naturals)]) (cons (wanted-id w) (index-for w (fits w) (take order i)))))
       (define refusals (map (lambda (w) (index-for w (fits w) (filter (lambda (o) (pair? (ties w (list o)))) order))) negative))
       (define tried (box 200000))
       (define rows '())
       (define n 0)
       (let/ec stop
         (let go ([row (hash)] [steps steps])
           (set-box! tried (sub1 (unbox tried)))
           (when (negative? (unbox tried)) (raise-too-much))
           (cond [(null? steps)
                  (unless (ormap (lambda (r) (pair? (r row))) refusals)
                    (when (= n most-answers) (set! n (add1 n)) (stop (void)))
                    (set! n (add1 n))
                    (set! rows (cons row rows)))]
                 [else (for ([c (in-list ((cdar steps) row))]) (go (hash-set row (caar steps) c) (cdr steps)))])))
       (found (reverse rows) (> n most-answers) #f))]))

;; ---- changing a question ----------------------------------------------------------------------------

;; Another card of this kind. Where it says the name of the first ones, or they its name, the blank is shared from the start.
(define (ask-for s q sort)
  (define id (add1 (apply max 0 (map wanted-id (question-cards q)))))
  (define w (wanted id sort (hash) #f))
  (define link (for/or ([o (in-list (question-cards q))]) (define l (likely-link s (wanted-sort o) sort)) (and l (cons (cons id (cdr l)) (cons (wanted-id o) (car l))))))
  (question (append (question-cards q) (list w)) (if link (append (question-links q) (list link)) (question-links q))))
;; The two fields of two kinds that say the same: most of what stands in one of them stands in the other
(define (likely-link s a b)
  (define (columns sort)
    (for/list ([f (in-list (fields-of s sort))] #:when (member (part-type f) '("text" "choice")))
      (cons (thing-id f) (for*/hash ([c (in-list (cards-of s sort))] [v (in-value (string-foldcase (string-trim (format "~a" (stored c f)))))] #:unless (string=? "" v)) (values v #t)))))
  (define (share x y) (define least (min (hash-count x) (hash-count y))) (if (= 0 least) 0 (/ (for/sum ([k (in-hash-keys x)]) (if (hash-has-key? y k) 1 0)) least)))
  (define scored (if (equal? a b) '() (for*/list ([x (in-list (columns a))] [y (in-list (columns b))]) (list (share (cdr x) (cdr y)) (car x) (car y)))))
  (define best (and (pair? scored) (argmax first scored)))
  (and best (> (first best) 1/2) (cons (second best) (third best))))
(define (change-card q id f) (struct-copy question q [cards (map (lambda (w) (if (= id (wanted-id w)) (f w) w)) (question-cards q))]))
(define (without-card q id)
  (question (filter (lambda (w) (not (= id (wanted-id w)))) (question-cards q)) (filter (lambda (l) (not (or (= id (caar l)) (= id (cadr l))))) (question-links q))))
(define (write-given q id f t) (change-card q id (lambda (w) (struct-copy wanted w [given (if (string=? "" t) (hash-remove (wanted-given w) f) (hash-set (wanted-given w) f t))]))))
(define (set-none q id v) (change-card q id (lambda (w) (struct-copy wanted w [none? v]))))
;; The blank at one place is that of another, or its own again. A place says so once, and others may say it of that place.
(define (link-place q place to)
  (define rest (filter (lambda (l) (not (equal? place (car l)))) (question-links q)))
  (struct-copy question q [links (if (and to (not (= (car to) (car place)))) (append (filter (lambda (l) (not (equal? l (cons to place)))) rest) (list (cons place to))) rest)]))
;; Those on the other cards that it could share a blank with
(define (places-for s q place)
  (for*/list ([w (in-list (question-cards q))] #:unless (= (wanted-id w) (car place)) [f (in-list (reading-order (fields-of s (wanted-sort w))))] #:unless (equal? "long" (part-type f))) (cons (wanted-id w) (thing-id f))))
;; Without what was deleted since
(define (still-asked s q)
  (define cards (for/list ([w (in-list (question-cards q))] #:when (store-thing s (wanted-sort w))) (struct-copy wanted w [given (for/hash ([(f t) (in-hash (wanted-given w))] #:when (store-thing s f)) (values f t))])))
  (define ids (map wanted-id cards))
  (define new (question cards (filter (lambda (l) (and (memv (caar l) ids) (memv (cadr l) ids) (store-thing s (cdar l)) (store-thing s (cddr l)))) (question-links q))))
  (if (equal? new q) q new))

;; ---- in words ---------------------------------------------------------------------------------------

;; Each Repair where Status is waiting, and the Customer whose Name is its Customer
(define (question-words s q)
  (define (field f) (name-of (store-thing s f)))
  (define (kind w) (name-of (store-thing s (wanted-sort w))))
  (define cards (question-cards q))
  (define (called w)                                 ; two of one kind are told apart
    (define alike (filter (lambda (o) (equal? (wanted-sort o) (wanted-sort w))) cards))
    (if (null? (cdr alike)) (format "the ~a" (kind w)) (format "the ~a ~a" (list-ref '("first" "second" "third" "fourth" "fifth" "sixth") (min 5 (index-of alike w))) (kind w))))
  (define (says f t)
    (match (regexp-match #px"^(?i:(<=|>=|<>|<|>|=|not\\b)?)\\s*(.*)$" (string-trim t))
      [(list _ op rest) (define looks? (and (not op) (member (part-type (store-thing s f)) '("text" "long")) (not (string-ci=? rest "empty"))))
                        (format "~a ~a ~a" (field f) (case (and op (string-downcase op)) [("<") "is less than"] [(">") "is more than"] [("<=") "is at most"] [(">=") "is at least"] [("not" "<>") "is not"] [else (if looks? "has" "is")]) (if looks? (format "“~a”" rest) rest))]))
  (define-values (texts _)
    (for/fold ([out '()] [before '()] #:result (values (reverse out) before)) ([w (in-list (append (filter (lambda (w) (not (wanted-none? w))) cards) (filter wanted-none? cards)))])
      (define tests (for/list ([f (in-list (reading-order (fields-of s (wanted-sort w))))] #:when (hash-has-key? (wanted-given w) (thing-id f))) (says (thing-id f) (hash-ref (wanted-given w) (thing-id f)))))
      (define shared
        (filter-map (lambda (l)
                      (define-values (mine theirs) (cond [(= (caar l) (wanted-id w)) (values (car l) (cdr l))] [(= (cadr l) (wanted-id w)) (values (cdr l) (car l))] [else (values #f #f)]))
                      (define other (and theirs (findf (lambda (o) (= (car theirs) (wanted-id o))) before)))
                      (and other (format "~a is the ~a of ~a" (field (cdr mine)) (field (cdr theirs)) (called other))))
                    (question-links q)))
      (define conditions (append tests shared))
      (define head (cond [(wanted-none? w) (format "there is no ~a" (kind w))] [(null? before) (format "Each ~a" (kind w))] [else (format "with each ~a" (kind w))]))
      (values (cons (if (null? conditions) head (format "~a where ~a" head (string-join conditions " and "))) out) (append before (list w)))))
  (if (null? texts) "" (string-append (string-join texts ", ") ".")))

;; ---- keeping one ------------------------------------------------------------------------------------

(define (keep-question s name q)
  (define fields
    (hasheq 'name name
            'cards (for/list ([w (in-list (question-cards q))]) (list (wanted-id w) (wanted-sort w) (wanted-none? w) (for/list ([(f t) (in-hash (wanted-given w))]) (list f t))))
            'links (for/list ([l (in-list (question-links q))]) (list (caar l) (cdar l) (cadr l) (cddr l)))))
  (define old (findf (lambda (t) (string-ci=? name (thing-field t 'name))) (kept-questions s)))
  (if old (for/fold ([s s]) ([(k v) (in-hash fields)]) (set-field s (thing-id old) k v)) (let-values ([(s* _) (add-thing s 'question fields)]) s*)))
(define (kept-questions s) (store-things s 'question))
(define (thing->question s t)
  (still-asked s (question (for/list ([c (in-list (thing-field t 'cards '()))]) (match c [(list id sort none? given) (wanted id sort (for/hash ([g (in-list given)]) (values (first g) (second g))) none?)]))
                           (for/list ([l (in-list (thing-field t 'links '()))]) (match l [(list a f b g) (cons (cons a f) (cons b g))])))))
