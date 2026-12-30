#lang racket/base
;; Formulas as a person says them, and how each result came about.
;;
;;   Hours * Hourly rate + sum of Price of Parts
;;   if Paid then "Done" else "Owes " & Total
;;   Name of Customer        Due - Received        count of Repairs        Due is not empty
;;
;; A name may have several words. `of` goes from one thing to another: Name of Customer is the name of what Customer leads to. Names
;; that are no plain words stand in brackets: [Paid?]. What a name means is asked of the caller, so this knows neither records nor
;; cards: (lookup name id) gives a value, an item, a list of items, a `how` for something worked out itself, or 'unknown. id is #f for the thing that the formula belongs to, and else the id of an item that lookup gave before.
;;
;; Values are strings, booleans, exact numbers and 'empty. Nothing ever comes out as a question mark: a result is a value, 'empty with what
;; is missing, or a problem in words.
(require racket/contract/base racket/list racket/match racket/string)
(provide
 (contract-out
  [struct item ([id any/c] [name string?])]
  [struct how ([what string?] [value any/c] [parts (listof how?)] [note (or/c #f string?)] [about any/c])]
  [struct problem ([words string?])]
  [struct wrong ([words string?] [at exact-nonnegative-integer?])]           ; what can't be read, and where
  [struct name-at ([name string?] [start exact-nonnegative-integer?] [end exact-nonnegative-integer?])]
  [formula? (-> any/c boolean?)]
  [formula-text (-> formula? string?)]
  [parse-formula (-> string? (or/c formula? wrong?))]
  [formula-paths (-> formula? (listof (listof name-at?)))]                    ; each `A of B of C` as (A B C)
  [evaluate (-> formula? (-> string? any/c any/c) how?)]
  [name->text (-> string? string?)]
  [exact (-> real? exact-rational?)]
  [number->words (-> exact-rational? string?)]
  [date->days (-> any/c (or/c #f exact-integer?))]
  [days->date (-> exact-integer? string?)]))

(define (exact-rational? v) (and (rational? v) (exact? v)))
(struct item (id name) #:transparent)
;; what: the words of the formula, or a name. about: an item's id where that name was looked up, to go there. note: a remark for a person
(struct how (what value parts note about) #:transparent)
(struct problem (words) #:transparent)
(struct wrong (words at) #:transparent)
(struct name-at (name start end) #:transparent)
(struct formula (text tree))

;; ---- numbers and dates ------------------------------------------------------------------------------

;; 0.1 is a tenth here, so that sums of money come out right
(define (exact n) (if (exact? n) n (string->number (number->string n) 10 'read 'decimal-as-exact)))
(define (number->words n)
  (define sign (if (negative? n) "-" ""))
  (define whole (let ([x (* 10000 (abs n))]) (floor (+ x 1/2))))     ; to four places, the half up
  (define-values (before after) (quotient/remainder whole 10000))
  (define places (string-trim (pad after 4) "0" #:left? #f #:repeat? #t))
  (define shown (cond [(string=? places "") ""] [(= 1 (string-length places)) (string-append "." places "0")] [else (string-append "." places)]))
  (if (zero? whole) "0" (string-append sign (number->string before) shown)))
(define (pad n width) (let ([t (number->string n)]) (string-append (make-string (max 0 (- width (string-length t))) #\0) t)))

;; Days since the first of March of the year 0, so that a leap day is a year's last
(define (days-of y m d)
  (define year (if (<= m 2) (sub1 y) y))
  (+ (* 365 year) (quotient year 4) (- (quotient year 100)) (quotient year 400) (quotient (+ (* 153 (modulo (+ m 9) 12)) 2) 5) (sub1 d)))
(define (date->days v)
  (match (and (string? v) (regexp-match #px"^(\\d{4})-(\\d\\d)-(\\d\\d)$" v))
    [(list _ y m d)
     (define-values (year month day) (apply values (map string->number (list y m d))))
     (and (<= 1 month 12) (<= 1 day 31) (> year 0) (let ([n (days-of year month day)]) (and (equal? v (days->date n)) n)))]
    [_ #f]))
(define (days->date n)
  (define year (let loop ([y (quotient (* 10000 n) 3652425)]) (cond [(> (days-of y 3 1) n) (loop (sub1 y))] [(<= (days-of (add1 y) 3 1) n) (loop (add1 y))] [else y])))
  (define day (- n (days-of year 3 1)))
  (define m (quotient (+ (* 5 day) 2) 153))
  (define month (add1 (modulo (+ m 2) 12)))
  (format "~a-~a-~a" (pad (if (<= month 2) (add1 year) year) 4) (pad month 2) (pad (add1 (- day (quotient (+ (* 153 m) 2) 5))) 2)))

;; ---- reading ----------------------------------------------------------------------------------------

(define keywords '("if" "then" "else" "and" "or" "not" "is" "of" "sum" "count" "average" "largest" "smallest" "yes" "no" "empty"))
(define totals '("sum" "count" "average" "largest" "smallest"))
(struct token (kind value start end))
(define (stop! words at) (raise (wrong words at)))

(define word-pattern #px"^(?:\\p{L}|_)(?:\\p{L}|\\p{N}|[_'])*")
;; A name as it has to be written in a formula
(define (name->text name)
  (define words (string-split name))
  (if (and (pair? words) (string=? name (string-join words)) (andmap (lambda (w) (and (regexp-match-exact? word-pattern w) (not (member (string-downcase w) keywords)))) words))
      name
      (format "[~a]" name)))

(define (tokens t)
  (define end (string-length t))
  (define (match-at rx i) (let ([m (regexp-match rx t i)]) (and m (car m))))
  (let loop ([i 0] [done '()])
    (define (add kind value to) (loop to (cons (token kind value i to) done)))
    (cond
      [(= i end) (reverse (cons (token 'end #f end end) done))]
      [(char-whitespace? (string-ref t i)) (loop (add1 i) done)]
      [(match-at #px"^(?:\\d+(?:\\.\\d+)?|\\.\\d+)" i) => (lambda (m) (add 'number (string->number m 10 'read 'decimal-as-exact) (+ i (string-length m))))]
      [(match-at #px"^\"[^\"]*\"" i) => (lambda (m) (add 'string (substring m 1 (sub1 (string-length m))) (+ i (string-length m))))]
      [(match-at #px"^\\[[^]]+\\]" i) => (lambda (m) (add 'name (string-trim (substring m 1 (sub1 (string-length m)))) (+ i (string-length m))))]
      [(match-at word-pattern i)
       => (lambda (m)
            (define to (+ i (string-length m)))
            (define low (string-downcase m))
            (define before (and (pair? done) (car done)))
            (cond [(member low keywords) (add 'word low to)]
                  [(and before (eq? 'words (token-kind before)))       ; the next word of the same name
                   (loop to (cons (token 'words (string-append (token-value before) " " m) (token-start before) to) (cdr done)))]
                  [else (add 'words m to)]))]
      [(match-at #px"^(?:<=|>=|<>|[-+*/&=<>()])" i) => (lambda (m) (add 'sign m (+ i (string-length m))))]
      [(memv (string-ref t i) '(#\× #\·)) (add 'sign "*" (add1 i))]
      [(memv (string-ref t i) '(#\÷)) (add 'sign "/" (add1 i))]
      [(memv (string-ref t i) '(#\−)) (add 'sign "-" (add1 i))]
      [(memv (string-ref t i) '(#\" #\[)) (stop! (if (char=? #\" (string-ref t i)) "The text that begins here has no end: it needs a second \"." "The name that begins here has no end: it needs a ].") i)]
      [else (stop! (format "~a has no meaning in a formula." (string-ref t i)) i)])))

;; A part of the tree is (node kind start end more ...). kinds: value, path, total, sign, minus, not, if
(struct node (kind start end parts))
(define (parse-formula t)
  (with-handlers ([wrong? values])
    (define left (tokens t))
    (define (now) (car left))
    (define (next!) (begin0 (car left) (unless (eq? 'end (token-kind (car left))) (set! left (cdr left)))))
    (define (is? kind . values) (and (eq? kind (token-kind (now))) (member (token-value (now)) values) #t))
    (define (need! kind value words) (if (is? kind value) (next!) (stop! words (token-start (now)))))
    (define (chain read signs)
      (let loop ([a (read)])
        (if (or (apply is? 'sign signs) (apply is? 'word signs))
            (let* ([s (token-value (next!))] [b (read)]) (loop (node 'sign (node-start a) (node-end b) (list (if (string=? s "is") "=" s) a b))))
            a)))
    (define (whole)
      (cond [(is? 'word "if")
             (define start (token-start (next!)))
             (define test (whole))
             (need! 'word "then" "`then` is expected here, after what `if` asks.")
             (define a (whole))
             (need! 'word "else" "`else` is expected here: what it is otherwise.")
             (define b (whole))
             (node 'if start (node-end b) (list test a b))]
            [else (chain (lambda () (chain negated '("and"))) '("or"))]))
    (define (negated)
      (if (is? 'word "not") (let* ([start (token-start (next!))] [a (negated)]) (node 'not start (node-end a) (list a))) (compared)))
    (define (compared)
      (define a (added))
      (if (or (is? 'sign "=" "<>" "<" ">" "<=" ">=") (is? 'word "is"))
          (let* ([s (token-value (next!))] [no? (and (string=? s "is") (is? 'word "not") (next!) #t)] [b (added)])
            (node 'sign (node-start a) (node-end b) (list (cond [no? "<>"] [(string=? s "is") "="] [else s]) a b)))
          a))
    (define (added) (chain multiplied '("+" "-" "&")))
    (define (multiplied) (chain single '("*" "/")))
    (define (single)
      (define k (now))
      (case (token-kind k)
        [(number string) (next!) (node 'value (token-start k) (token-end k) (list (token-value k)))]
        [(words name) (path)]
        [(sign)
         (cond [(is? 'sign "-") (next!) (let ([a (single)]) (node 'minus (token-start k) (node-end a) (list a)))]
               [(is? 'sign "(") (next!) (let* ([a (whole)] [end (need! 'sign ")" "A ) is expected here.")]) (node (node-kind a) (token-start k) (token-end end) (node-parts a)))]
               [else (stop! (format "A name or a number is expected before ~a." (token-value k)) (token-start k))])]
        [(word)
         (cond [(is? 'word "yes" "no") (next!) (node 'value (token-start k) (token-end k) (list (string=? "yes" (token-value k))))]
               [(is? 'word "empty") (next!) (node 'value (token-start k) (token-end k) (list 'empty))]
               [(member (token-value k) totals)
                (next!)
                (need! 'word "of" (format "`of` is expected here, as in ~a of Price of Parts." (token-value k)))
                (unless (memq (token-kind (now)) '(words name)) (stop! "The name of what is counted or added is expected here." (token-start (now))))
                (define p (path))
                (node 'total (token-start k) (node-end p) (list (token-value k) p))]
               [else (stop! (format "A name or a number is expected before `~a`." (token-value k)) (token-start k))])]
        [else (stop! (if (= 0 (token-start k)) "There is nothing here yet." "Something is missing at the end.") (token-start k))]))
    (define (path)
      (let loop ([names '()])
        (define k (next!))
        (unless (memq (token-kind k) '(words name)) (stop! "A name is expected after `of`." (token-start k)))
        (define more (cons (name-at (token-value k) (token-start k) (token-end k)) names))
        (if (is? 'word "of") (begin (next!) (loop more)) (node 'path (name-at-start (last more)) (token-end k) (reverse more)))))
    (define tree (whole))
    (unless (eq? 'end (token-kind (now)))
      (stop! (if (memq (token-kind (now)) '(words name number string)) "A sign such as + or * is expected before this." (format "`~a` can't stand here." (token-value (now)))) (token-start (now))))
    (formula t tree)))

(define (formula-paths f)
  (let walk ([n (formula-tree f)])
    (if (eq? 'path (node-kind n)) (list (node-parts n)) (append-map walk (filter node? (node-parts n))))))

;; ---- working out ------------------------------------------------------------------------------------

(define (evaluate f lookup)
  (define (words-of n) (string-trim (substring (formula-text f) (node-start n) (node-end n))))
  (define (work n)
    (define (result value [parts '()] [note #f]) (how (words-of n) value parts note #f))
    ;; what is missing or wrong in a part is missing or wrong in the whole
    (define (with parts proc)
      (cond [(ormap (lambda (h) (and (problem? (how-value h)) (how-value h))) parts) => (lambda (p) (result p parts))]
            [(findf (lambda (h) (eq? 'empty (how-value h))) parts) => (lambda (h) (result 'empty parts (or (how-note h) (format "~a is empty." (how-what h)))))]
            [else (define v (apply proc (map how-value parts))) (result v parts)]))
    (define (number-in v h) (if (rational? v) v (problem (format "~a is ~a, and a number is needed there." (how-what h) (kind-of v)))))
    (match* ((node-kind n) (node-parts n))
      [('value (list v)) (result v)]
      [('path names) (follow names)]
      [('minus (list a)) (define h (work a)) (with (list h) (lambda (v) (let ([x (number-in v h)]) (if (problem? x) x (- x)))))]
      [('not (list a)) (define h (work a)) (with (list h) (lambda (v) (if (boolean? v) (not v) (problem (format "`not` needs yes or no, and ~a is ~a." (how-what h) (kind-of v))))))]
      [('if (list q a b))
       (define h (work q))
       (define v (how-value h))
       (cond [(problem? v) (result v (list h))]
             [(or (boolean? v) (eq? v 'empty))             ; nothing said counts as no, as an empty check box does
              (define then (work (if (eq? v #t) a b)))
              (result (how-value then) (list h then) (how-note then))]
             [else (result (problem (format "`if` needs yes or no, and ~a is ~a." (how-what h) (kind-of v))) (list h))])]
      [('total (list kind p)) (define h (work p)) (total n kind h result)]
      [('sign (list (and s (or "and" "or")) a b))
       (define hs (list (work a) (work b)))
       (define (said h) (let ([v (how-value h)]) (cond [(eq? v 'empty) #f] [(or (boolean? v) (problem? v)) v] [else (problem (format "`~a` needs yes or no, and ~a is ~a." s (how-what h) (kind-of v)))])))
       (define vs (map said hs))
       (result (or (findf problem? vs) (if (string=? s "and") (and (first vs) (second vs)) (or (first vs) (second vs)))) hs)]
      [('sign (list (and s (or "=" "<>")) a b))
       (define hs (list (work a) (work b)))
       (define-values (x y) (values (how-value (first hs)) (how-value (second hs))))
       (define (none? v) (or (memq v '(empty ())) (equal? v "")))
       (define same? (or (equal? x y) (and (none? x) (none? y) #t) (and (string? x) (string? y) (string-ci=? x y)) (and (item? x) (string? y) (string-ci=? (item-name x) y))))
       (result (or (findf problem? (list x y)) (if (string=? s "=") same? (not same?))) hs)]
      [('sign (list "&" a b))
       (define hs (list (work a) (work b)))
       (define vs (map how-value hs))
       (result (or (findf problem? vs) (string-append* (map value->words vs))) hs)]
      [('sign (list s a b))
       (define hs (list (work a) (work b)))
       (with hs (lambda (x y) (calculate s x y (first hs) (second hs) number-in)))]))
  (define (follow names)
    (define what (string-join (map name-at-name names) " of "))
    (let loop ([left (reverse names)] [from (list (item #f ""))] [many? #f])
      (define name (name-at-name (car left)))
      (define found (for/list ([i (in-list from)]) (cons i (lookup name (item-id i)))))
      (define unknown? (ormap (lambda (p) (eq? 'unknown (cdr p))) found))
      (cond
        [unknown? (how what (problem (if (item-id (first from)) (format "~a has nothing called ~a." (item-name (first from)) name) (format "Nothing here is called ~a." name))) '() #f #f)]
        [else
         (define values-of (for/list ([p (in-list found)]) (cons (car p) (let ([v (cdr p)]) (if (how? v) (how-value v) v)))))
         (define now-many? (or many? (ormap (lambda (p) (list? (cdr p))) values-of)))
         (cond
           [(null? (cdr left))
            (define (one p v) (define w (cdr p)) (how (if (item-id (car p)) (format "~a of ~a" name (item-name (car p))) name) v (if (how? w) (how-parts* w) '()) (and (how? w) (how-note w)) (item-id (car p))))
            (cond [now-many?
                   (define each (append* (for/list ([p (in-list found)] [v (in-list values-of)])
                                           (if (list? (cdr v)) (for/list ([i (in-list (cdr v))]) (how (item-name i) i '() #f (item-id i))) (list (one p (cdr v)))))))
                   (how what (map how-value each) each #f #f)]
                  [else (define h (one (first found) (cdr (first values-of)))) (struct-copy how h [what (if (item-id (car (first found))) (how-what h) what)])])]
           [else
            (define next (append* (for/list ([p (in-list values-of)]) (define v (cdr p)) (cond [(list? v) v] [(item? v) (list v)] [(eq? v 'empty) '()] [else (list v)]))))
            (define stray (findf (lambda (v) (not (item? v))) next))
            (cond [(problem? stray) (how what stray '() #f #f)]
                  [stray (how what (problem (format "~a is ~a and leads nowhere, so it has no ~a." name (kind-of stray) (name-at-name (cadr left)))) '() #f #f)]
                  [(null? next) (if now-many? (how what '() '() #f #f) (how what 'empty '() (format "~a is empty." name) #f))]
                  [else (loop (cdr left) next now-many?)])])])))
  (define (how-parts* w) (if (null? (how-parts w)) '() (list w)))
  (define (total n kind h result)
    (define v (how-value h))
    (cond
      [(problem? v) (result v (list h))]
      [else
       (define all (if (list? v) v (list v)))
       (define there (filter (lambda (x) (not (eq? x 'empty))) all))
       (define missing (- (length all) (length there)))
       (define note (and (positive? missing) (not (string=? kind "count")) (format "~a of ~a ~a empty and not counted." missing (length all) (if (= 1 missing) "is" "are"))))
       (define broken (findf problem? there))
       (define numbers? (andmap rational? there))
       (define dates? (and (pair? there) (andmap date->days there)))
       (define (least before?) (for/fold ([m (car there)]) ([x (in-list (cdr there))]) (if (before? x m) x m)))
       (result
        (cond
          [broken broken]
          [(string=? kind "count") (length there)]
          [(and (null? there) (string=? kind "sum")) 0]
          [(null? there) 'empty]
          [(and dates? (string=? kind "largest")) (least string>?)]
          [(and dates? (string=? kind "smallest")) (least string<?)]
          [(not numbers?) (problem (format "`~a` needs numbers, and ~a is ~a." kind (how-what h) (kind-of (findf (lambda (x) (not (rational? x))) there))))]
          [else (case kind [("sum") (apply + there)] [("average") (/ (apply + there) (length there))] [("largest") (apply max there)] [else (apply min there)])])
        (list h) (or note (and (null? there) "There are none.")))]))
  (work (formula-tree f)))

(define (calculate s x y hx hy number-in)
  (define-values (dx dy) (values (date->days x) (date->days y)))
  (define compare (case s [("<") <] [(">") >] [("<=") <=] [(">=") >=] [else #f]))
  (cond
    [(and compare dx dy) (compare dx dy)]
    [(and (string=? s "-") dx dy) (- dx dy)]
    [(and (member s '("+" "-")) dx (exact-integer? y)) (days->date (if (string=? s "+") (+ dx y) (- dx y)))]
    [(and (string=? s "+") dy (exact-integer? x)) (days->date (+ x dy))]
    [else
     (define-values (a b) (values (number-in x hx) (number-in y hy)))
     (cond [(problem? a) a] [(problem? b) b]
           [compare (compare a b)]
           [else (case s [("+") (+ a b)] [("-") (- a b)] [("*") (* a b)]
                   [else (if (zero? b) (problem (format "~a is 0, and nothing can be divided by it." (how-what hy))) (/ a b))])])]))
(define (kind-of v)
  (cond [(rational? v) "a number"] [(boolean? v) "yes or no"] [(date->days v) "a date"] [(string? v) "text"] [(item? v) "another record"] [(list? v) "several"] [else "nothing"]))
(define (value->words v)
  (cond [(eq? v 'empty) ""] [(boolean? v) (if v "Yes" "No")] [(rational? v) (number->words v)] [(item? v) (item-name v)] [(list? v) (string-join (map value->words v) ", ")] [(string? v) v] [else (problem-words v)]))
(provide (contract-out [value->words (-> any/c string?)]))
