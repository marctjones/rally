#lang racket/base
;; A stack of cards, without a window: one immutable value of things (../base/things.rkt). Whatever changes a stack is a function from the old one
;; to the new, and knows nothing of steps: the program that calls it says what the step is called, and Rally's `work` keeps it.
;;
;;   sort       a kind of card: a name, and the script of its cards
;;   part       what is drawn: on a sort, for all of its cards, or on one card. what: field, button, words, line, box, oval or ink.
;;              left, top, width, height in points; a field has a label, a type, choices or a formula; a button a label and a script
;;   card       of a sort; what is typed in a field is under the field's id
;;   slip       a text on the desk, of no kind yet; tray: a kind of card that lies there as a table (piles.rkt)
;;   proposal   what an assistant proposes: one part or one change of a script, with a reason. It is nothing before a person accepts it.
;;
;; A name in a script or a formula is changed with what it names, unless it could mean something else.
(require racket/contract/base racket/list racket/match racket/string "../base/things.rkt" "../base/formula.rkt" "script.rkt")
(provide
 (contract-out
  [board-width real?] [board-step exact-positive-integer?] [whats (listof string?)] [types (listof (cons/c string? string?))]
  [new-stack (->* () (string?) things?)]
  [stack-fault (-> things? (or/c #f string?))]
  [without-loose (-> things? things?)]
  [clash-words (-> things? id/c (or/c #f symbol?) string?)]
  ;; ---- asking
  [sorts (-> things? (listof thing?))]
  [name-of (-> thing? string?)]
  [cards-of (-> things? id/c (listof thing?))]
  [card-sort (-> things? id/c (or/c #f thing?))]
  [card-title (-> things? id/c string?)]
  [parts-of (-> things? id/c (listof thing?))]
  [fields-of (-> things? id/c (listof thing?))]
  [reading-order (-> (listof thing?) (listof thing?))]
  [part-what (-> thing? string?)] [part-type (-> thing? string?)]
  [part-box (-> thing? (list/c real? real? real? real?))]
  [stored (-> thing? thing? plain/c)]
  [shown-text (-> things? id/c thing? day/c (values string? boolean?))]
  [text-trouble (-> thing? string? (or/c #f string?))]
  [text->value (-> thing? string? plain/c)]
  [make-lookup (->* (things? (or/c #f id/c) day/c) (#:made hash? #:work (box/c exact-integer?)) (-> string? any/c any/c))]
  [value->plain (-> thing? any/c (or/c problem? plain/c))]
  [find-field (-> things? id/c string? (or/c #f thing?))]
  [find-sort (-> things? string? (or/c #f thing?))]
  [find-card (-> things? any/c (or/c #f id/c))]
  [script-trouble (->* (things? thing?) (string?) (or/c #f trouble?))]
  [formula-trouble (-> things? thing? string? (or/c #f string?))]
  [name-trouble (-> things? thing? string? (or/c #f string?))]
  [troubles (-> things? (listof (cons/c thing? string?)))]
  [stack-reaches (-> things? (listof (list/c thing? symbol? string?)))]
  ;; ---- changing
  [add-sort (-> things? (values things? id/c))]
  [remove-sort (-> things? id/c things?)]
  [add-card (-> things? id/c (values things? id/c))]
  [remove-card (-> things? id/c things?)]
  [set-value (-> things? id/c thing? plain/c things?)]
  [add-kind (-> things? string? (values things? id/c))]
  [add-field (->* (things? id/c string? string?) (#:choices (listof string?) #:reads string?) (values things? id/c))]
  [add-part (->* (things? id/c string? real? real? real? real?) (#:type string? #:ink (listof real?)) (values things? id/c))]
  [place-part (-> things? id/c real? real? real? real? things?)]
  [set-part (-> things? id/c symbol? plain/c things?)]
  [called (-> thing? string?)]
  [give-name (-> things? id/c string? things?)]
  [remove-part (-> things? id/c things?)]
  [free-place (->* (things? id/c real? real?) ((listof (list/c real? real? real? real?))) (cons/c real? real?))]
  [usual-size (-> string? string? (values real? real?))]
  ;; ---- what an assistant proposes
  [proposals (-> things? (listof thing?))]
  [propose-part (->* (things? id/c string? string? string? #:author string?) (#:type string? #:choices (listof string?) #:formula string? #:script string?) (or/c things? string?))]
  [propose-script (-> things? id/c string? string? string? #:author string? (or/c things? string?))]
  [proposal-trouble (-> things? thing? (or/c #f string?))]
  [proposal-name (-> things? thing? string?)]
  [accept (-> things? id/c (or/c things? string?))]
  [refuse (-> things? id/c things?)]
  [stack->jsexpr (-> things? string? hash?)]))

(define day/c string?)
(define board-width 640)
(define board-step 8)
(define whats '("field" "button" "words" "line" "box" "oval" "ink"))
(define types '(("text" . "Text") ("long" . "Several lines") ("number" . "Number") ("date" . "Date") ("yes-no" . "Yes or no") ("choice" . "One of a list") ("formula" . "Worked out")))

(define (new-stack [name "Card"])
  (define-values (s sort) (add-thing no-things 'sort (hasheq 'name name 'script "")))
  (define-values (s* _) (add-thing s 'card (hasheq 'sort sort)))
  s*)

;; What keeps things from being a stack, or #f: of a file, which can come from anywhere, and of a step that is taken back while others stand on it.
(define (stack-fault s)
  (define (strings? l) (and (list? l) (andmap string? l)))
  (define (size? v) (and (rational? v) (<= 0 v 100000)))
  (define (sort? id) (and (id/c id) (let ([t (store-thing s id)]) (and t (eq? 'sort (thing-kind t))))))
  (define (place? id) (or (sort? id) (and (id/c id) (let ([t (store-thing s id)]) (and t (eq? 'card (thing-kind t)))))))
  (define (part-checks more)
    (list* (cons 'left size?) (cons 'top size?) (cons 'width size?) (cons 'height size?) (cons 'type (lambda (v) (or (equal? v "") (assoc v types)))) (cons 'choices strings?)
           (cons 'ink (lambda (l) (and (list? l) (even? (length l)) (andmap size? l)))) (cons 'label string?) (cons 'formula string?) (cons 'script string?) (cons 'reads string?) more))
  ;; a question that is kept (asking.rkt): what it names may be gone, but it has to have this form
  (define (question-cards? l) (and (list? l) (andmap (lambda (c) (match c [(list (? exact-nonnegative-integer?) (? id/c) (? boolean?) (list (list (? id/c) (? string?)) ...)) #t] [_ #f])) l)))
  (define (question-links? l) (and (list? l) (andmap (lambda (c) (match c [(list (? exact-nonnegative-integer?) (? id/c) (? exact-nonnegative-integer?) (? id/c)) #t] [_ #f])) l)))
  (define checks
    (hasheq 'sort (list (cons 'name string?) (cons 'script string?))
            'card (list (cons 'sort sort?))
            'part (part-checks (list (cons 'what (lambda (v) (member v whats))) (cons 'on place?)))
            'slip (list (cons 'text string?) (cons 'left size?) (cons 'top size?))
            'tray (list (cons 'sort sort?) (cons 'left size?) (cons 'top size?))
            'apart (list (cons 'ids strings?))
            'fact (list (cons 'slip id/c) (cons 'on id/c) (cons 'value string?) (cons 'words string?) (cons 'answer string?) (cons 'by string?) (cons 'card id/c))
            'question (list (cons 'name string?) (cons 'cards question-cards?) (cons 'links question-links?))
            'proposal (part-checks (list (cons 'what (lambda (v) (member v (cons "script" whats)))) (cons 'on (lambda (v) (and (id/c v) (or (not (store-thing s v)) (memq (thing-kind (store-thing s v)) '(sort part))))))
                                         (cons 'answer string?) (cons 'by string?) (cons 'reason string?) (cons 'old string?)))))
  (define needed (hasheq 'sort '(name) 'card '(sort) 'part '(what on left top width height) 'proposal '(what on answer by reason) 'slip '(text left top) 'tray '(sort left top) 'apart '(ids) 'question '(name cards links) 'fact '(slip on value words answer by)))
  (cond [(null? (sorts s)) "It holds no kind of card, so it is no stack."]
        [else
         (for*/or ([(kind its) (in-hash checks)] [t (in-list (store-things s kind))] [c (in-list its)])
           (define v (thing-field t (car c) absent-here))
           (and (if (eq? v absent-here) (memq (car c) (hash-ref needed kind)) (not ((cdr c) v)))
                (if (and (memq (car c) '(on sort)) (id/c v)) (format "~a belongs to something that is not there." (case kind [(part) (called t)] [(tray) "A table on the desk"] [else "A card"])) (format "~a of ~a is not right." (car c) (thing-id t)))))]))
(define absent-here (string->uninterned-symbol "absent"))

;; Two copies brought together can hold a part or a card whose kind or card one of them deleted: it goes too.
(define (without-loose s)
  (define (loose? t) (case (thing-kind t) [(card tray) (not (store-thing s (thing-field t 'sort)))] [(part) (not (store-thing s (thing-field t 'on)))] [else #f]))
  (define loose (filter loose? (store-things s '(card part tray))))
  (if (null? loose) s (without-loose (remove-all s loose))))
;; What two copies changed, each in its own way
(define (clash-words s id field)
  (define t (store-thing s id))
  (define part (and field (store-thing s (symbol->string field))))
  (cond [(not t) "Something that was deleted here and changed there"]
        [(not field) (format "~a, deleted there and changed here" (if (eq? 'card (thing-kind t)) (format "The card ~a" (card-title s id)) (called t)))]
        [part (format "~a of ~a" (name-of part) (card-title s id))]
        [else (format "~a of ~a" (case field [(label name) "The name"] [else (string-titlecase (symbol->string field))]) (called t))]))

;; ---- asking -----------------------------------------------------------------------------------------

;; What lies on what, worked out once for each store
(struct index (sorts parts cards))
(define indexes (make-weak-hasheq))
(define (index-of s)
  (or (hash-ref indexes s #f)
      (let ()
        (define (by things key) (for/fold ([h (hash)] #:result (for/hash ([(k v) (in-hash h)]) (values k (reverse v)))) ([t (in-list things)]) (hash-update h (thing-field t key) (lambda (l) (cons t l)) '())))
        (define i (index (store-things s 'sort) (by (store-things s 'part) 'on) (by (store-things s 'card) 'sort)))
        (hash-set! indexes s i)
        i)))
(define (sorts s) (index-sorts (index-of s)))
(define (cards-of s sort) (hash-ref (index-cards (index-of s)) sort '()))
(define (parts-on s id) (hash-ref (index-parts (index-of s)) id '()))
(define (card-sort s card) (define c (store-thing s card)) (and c (eq? 'card (thing-kind c)) (store-thing s (thing-field c 'sort))))
;; Of a card, those of its sort and its own; of a sort, its own
(define (parts-of s id)
  (define sort (card-sort s id))
  (if sort (append (parts-on s (thing-id sort)) (parts-on s id)) (parts-on s id)))
(define (fields-of s id) (filter (lambda (p) (equal? "field" (part-what p))) (parts-of s id)))
(define (name-of t) (thing-field t (if (eq? 'sort (thing-kind t)) 'name 'label)))
(define (part-what p) (thing-field p 'what "field"))
(define (part-type p) (thing-field p 'type "text"))
(define (part-box p) (for/list ([k (in-list '(left top width height))]) (thing-field p k 0)))
;; As a person reads a card: line by line. It is the order of Tab, of a screen reader and of a narrow window.
(define (reading-order parts)
  (define (at p) (match-define (list x y _ _) (part-box p)) (+ (* 10000 (floor (/ y 24))) x))
  (sort parts < #:key at))
(define (field-key p) (string->symbol (thing-id p)))
(define (stored card p) (thing-field card (field-key p) (if (equal? "yes-no" (part-type p)) #f "")))
(define (card-title s id)
  (define c (store-thing s id))
  (define f (and c (findf (lambda (f) (not (member (part-type f) '("yes-no" "long" "formula")))) (reading-order (fields-of s id)))))
  (define words (if f (let ([v (stored c f)]) (if (number? v) (number->words (exact v)) (format "~a" v))) ""))
  (cond [(not c) "a card that is gone"]
        [(string=? "" (string-trim words)) (format "~a ~a" (name-of (card-sort s id)) (add1 (or (index-where (cards-of s (thing-field c 'sort)) (lambda (x) (equal? id (thing-id x)))) 0)))]
        [else words]))

;; ---- names and what they lead to ----

(define (same? a b) (string-ci=? a b))
(define (find-field s id name) (findf (lambda (f) (same? name (name-of f))) (fields-of s id)))
;; A kind of card by its name, for one or for many: Cut, Cuts
(define (find-sort s name) (findf (lambda (t) (or (same? name (name-of t)) (same? name (string-append (name-of t) "s")))) (sorts s)))
;; A card as a script says it: the item of another card, or a title
(define (find-card s v)
  (cond [(item? v) (and (store-thing s (item-id v)) (item-id v))]
        [(string? v) (for*/first ([t (in-list (sorts s))] [c (in-list (cards-of s (thing-id t)))] #:when (same? v (card-title s (thing-id c)))) (thing-id c))]
        [else #f]))

(struct too-much ())
;; The names of a formula on one card, for ../base/formula.rkt. made: names that a script has made, to their values.
;; work: how much may still be looked up, so that no stack from somewhere else can keep the window from answering.
(define (make-lookup s card today #:made [made (hash)] #:work [work (box 100000)])
  (let make ([doing '()])
    (lambda (name id)
      (set-box! work (sub1 (unbox work)))
      (when (negative? (unbox work)) (raise (too-much)))
      (define here (or id card))
      (define f (and here (find-field s here name)))
      (define v
        (cond [(and (not id) (findf (lambda (k) (same? k name)) (hash-keys made))) => (lambda (k) (hash-ref made k))]
              [(and f (equal? "formula" (part-type f)))
               (define key (cons here (thing-id f)))
               (cond [(member key doing) (problem (format "~a is worked out from itself." (name-of f)))]
                     [else (define tree (parse-formula (thing-field f 'formula)))
                           ;; its names are those of its own card
                           (define inner (make (cons key doing)))
                           (if (wrong? tree) (problem (format "~a can't be worked out: ~a" (name-of f) (wrong-words tree))) (evaluate tree (lambda (name id) (inner name (or id here)))))])]
              [f (stored (store-thing s here) f)]
              [id 'unknown]
              [(same? name "today") today]
              [(same? name "empty") 'empty]
              [(same? name "newline") "\n"]
              [(same? name "this card") (if card (item card (card-title s card)) 'unknown)]
              [(find-sort s name) => (lambda (t) (for/list ([c (in-list (cards-of s (thing-id t)))]) (item (thing-id c) (card-title s (thing-id c)))))]
              [else 'unknown]))
      (cond [(equal? v "") 'empty] [(flonum? v) (exact v)] [else v]))))
(define (work-out s card today text)
  (define f (parse-formula text))
  (if (wrong? f)
      (problem (wrong-words f))
      (with-handlers ([too-much? (lambda (_) (problem "This is too much to work out."))]) (how-value (evaluate f (make-lookup s card today))))))
(define (raise-too-much) (raise (too-much)))
(provide (contract-out [too-much? (-> any/c boolean?)] [raise-too-much (-> none/c)]))
;; What shows in a field, and whether it is a problem
(define (shown-text s card f today)
  (define v (if (equal? "formula" (part-type f)) (work-out s card today (thing-field f 'formula)) (stored (store-thing s card) f)))
  (values (cond [(real? v) (number->words (exact v))] [else (value->words v)]) (problem? v)))

;; ---- values ----

(define (text-trouble f t)
  (define words (string-trim t))
  (cond [(string=? "" words) #f]
        [else (case (part-type f) [("number") (and (not (plain-number words)) "A number")] [("date") (and (not (date->days words)) "Year-month-day, as 2027-03-15")] [else #f])]))
(define (plain-number t) (define n (string->number t 10)) (and (real? n) (if (exact-integer? n) n (let ([x (exact->inexact n)]) (and (< -inf.0 x +inf.0) x)))))
(define (text->value f t)
  (case (part-type f) [("number") (or (plain-number (string-trim t)) "")] [("date") (string-trim t)] [("yes-no") (string-ci=? "yes" (string-trim t))] [else t]))
;; What a script or a formula gives, as a field keeps it
(define (value->plain f v)
  (define (no what) (problem (format "~a takes ~a." (name-of f) what)))
  (define words (value->words v))
  (cond
    [(problem? v) v]
    [(eq? v 'empty) (if (equal? "yes-no" (part-type f)) #f "")]
    [else
     (case (part-type f)
       [("formula") (problem (format "~a is worked out, so it can't be set." (name-of f)))]
       [("number") (cond [(real? v) (number->plain v)] [(plain-number (string-trim words)) => values] [else (no "a number")])]
       [("date") (if (date->days words) words (no "a date"))]
       [("yes-no") (if (boolean? v) v (no "yes or no"))]
       [("choice") (cond [(findf (lambda (c) (same? c words)) (thing-field f 'choices '())) => values] [else (no (format "one of ~a" (string-join (thing-field f 'choices '()) ", ")))])]
       [else words])]))
(define (number->plain v) (if (integer? v) (inexact->exact v) (let ([x (exact->inexact v)]) (if (< -inf.0 x +inf.0) x (problem "The number is too large.")))))

;; ---- what doesn't fit ----

(define plain-names '("today" "empty" "this card" "newline"))
;; What is wrong with a script on this part or sort, or with other words for it
(define (script-trouble s t [text (thing-field t 'script)])
  (define r (read-script text (if (eq? 'sort (thing-kind t)) 'card 'button)))
  (cond [(trouble? r) r]
        [else (define made (for/list ([u (in-list (script-uses r))] #:when (memq (use-role u) '(made let))) (use-name u)))
              (for/or ([u (in-list (script-uses r))]) (use-trouble s (owner-of s t) u made))]))
;; The sort, or the card with its sort, whose names hold for this part
(define (owner-of s t) (if (eq? 'sort (thing-kind t)) (thing-id t) (thing-field t 'on)))
(define (use-trouble s owner u made)
  (define name (use-name u))
  (define (known? id) (find-field s id name))
  (define (made?) (findf (lambda (m) (same? m name)) made))
  (define words
    (match* ((use-role u) (use-of u))
      [('kind _) (and (not (find-sort s name)) (format "There is no kind of card called ~a." name))]
      [('let of) #:when (and (eq? of 'own) (known? owner)) (format "~a is a field. It is written: set ~a to a value." name name)]
      [((or 'made 'let) _) (and (or (member (string-downcase name) plain-names) (find-sort s name)) (format "~a means something already. Another name is needed." name))]
      [(_ 'other) (and (not (or (made?) (for/or ([t (in-list (store-things s 'part))]) (and (equal? "field" (part-what t)) (same? name (name-of t)))))) (format "No card has a field called ~a." name))]
      [(_ of)
       (define id (if (eq? of 'own) owner (let ([t (find-sort s of)]) (and t (thing-id t)))))
       (and id (not (or (known? id) (made?) (member (string-downcase name) plain-names) (find-sort s name)))
            (format "There is no field called ~a~a." name (if (eq? of 'own) " here" (format " on ~a" of))))]))
  (and words (trouble (use-line u) words)))
(define (formula-trouble s f text)
  (define tree (parse-formula text))
  (cond [(wrong? tree) (wrong-words tree)]
        [else (define t (for/or ([u (in-list (formula-uses tree))]) (use-trouble s (thing-field f 'on) u '()))) (and t (trouble-words t))]))
;; Why a field or a kind of card can't have this name
(define (name-trouble s t name)
  (define words (string-trim name))
  (define others (if (eq? 'sort (thing-kind t)) (sorts s) (append-map (lambda (id) (filter (lambda (p) (equal? "field" (part-what p))) (parts-on s id))) (near s (thing-field t 'on)))))
  (cond [(and (eq? 'part (thing-kind t)) (not (equal? "field" (part-what t)))) #f]
        [(string=? "" words) "A name is needed"]
        [(regexp-match? #px"[]\\[\"\n]" words) "A name has no brackets, quotes or lines"]
        [(member (string-downcase words) plain-names) "This means something in scripts"]
        [(findf (lambda (o) (and (not (equal? (thing-id o) (thing-id t))) (same? words (name-of o)))) others) "Another one has this name"]
        [else #f]))
;; Where a field of the same name would be in the way: on a sort, its cards too; on a card, its sort too
(define (near s id) (if (card-sort s id) (list id (thing-id (card-sort s id))) (cons id (map thing-id (cards-of s id)))))
;; All that is wrong in the stack's scripts and formulas
(define (troubles s)
  (for*/list ([t (in-list (append (sorts s) (store-things s 'part)))]
              [w (in-value (cond [(or (eq? 'sort (thing-kind t)) (equal? "button" (part-what t))) (let ([p (script-trouble s t)]) (and p (format "Line ~a: ~a" (trouble-line p) (trouble-words p))))]
                                 [(and (equal? "field" (part-what t)) (equal? "formula" (part-type t))) (formula-trouble s t (thing-field t 'formula))]
                                 [else #f]))] #:when w)
    (cons t w)))
;; What scripts may ask for outside the stack, so that it can be read before anything runs
(define (stack-reaches s)
  (for*/list ([t (in-list (append (sorts s) (store-things s 'part)))] [text (in-value (thing-field t 'script))] #:unless (string=? "" text)
              [r (in-value (read-script text (if (eq? 'sort (thing-kind t)) 'card 'button)))] #:when (script? r) [reach (in-list (script-reaches r))])
    (list t (car reach) (cdr reach))))

;; ---- changing ---------------------------------------------------------------------------------------

(define (free-name taken name) (let loop ([n 2] [now name]) (if (member now taken string-ci=?) (loop (add1 n) (format "~a ~a" name n)) now)))
(define (add-sort s)
  (define-values (s1 sort) (add-thing s 'sort (hasheq 'name (free-name (map name-of (sorts s)) "Kind") 'script "")))
  (add-card s1 sort))
(define (remove-all s things) (for/fold ([s s]) ([t (in-list things)]) (remove-thing s (thing-id t))))
(define (remove-sort s id)
  (remove-all (for/fold ([s s]) ([c (in-list (cards-of s id))]) (remove-card s (thing-id c))) (cons (store-thing s id) (append (parts-on s id) (filter (lambda (t) (equal? id (thing-field t 'sort))) (store-things s 'tray))))))
;; A kind of card without a card, and a field for it in the first place that is free
(define (add-kind s name) (add-thing s 'sort (hasheq 'name (free-name (map name-of (sorts s)) name) 'script "")))
(define (add-field s sort name type #:choices [choices '()] #:reads [reads ""])
  (define-values (w h) (usual-size "field" type))
  (match-define (cons x y) (free-place s sort w h))
  (define-values (s* id) (new-part s sort "field" x y w h #:type type #:label name #:choices choices))
  (values (if (string=? "" reads) s* (set-field s* id 'reads reads)) id))
(define (add-card s sort) (add-thing s 'card (hasheq 'sort sort)))
(define (remove-card s id) (remove-all s (cons (store-thing s id) (parts-on s id))))
(define (set-value s id f v) (set-field s id (field-key f) v))

(define (snap v) (* board-step (round (/ (inexact->exact v) board-step))))
(define (usual-size what type)
  (case what
    [("field") (case type [("long") (values 304 128)] [("yes-no") (values 200 40)] [else (values 200 56)])]
    [("button") (values 144 40)] [("words") (values 200 32)] [("line") (values 200 8)] [else (values 120 80)]))
(define (part-word what) (case what [("field") "field"] [("button") "button"] [("words") "words"] [("ink") "drawing"] [else what]))
(define (all-fields s id) (append-map (lambda (n) (filter (lambda (p) (equal? "field" (part-what p))) (parts-on s n))) (near s id)))
(define (new-part s on what x y w h #:type [type "text"] #:label [label #f] #:ink [ink '()] #:choices [choices '()] #:formula [formula ""] #:script [script ""])
  (define names (map name-of (all-fields s on)))
  (define name (cond [(equal? what "field") (free-name names (or label "Field"))] [label label] [else (case what [("button") "Button"] [("words") "Words"] [else ""])]))
  (define tight? (equal? what "ink"))
  (add-thing s 'part (hasheq 'on on 'what what 'type type 'label name 'left (if tight? x (snap x)) 'top (if tight? y (snap y)) 'width (max board-step (if tight? w (snap w))) 'height (max board-step (if tight? h (snap h)))
                             'ink ink 'choices choices 'formula formula 'script script)))
(define (add-part s on what x y w h #:type [type "text"] #:ink [ink '()])
  (define (whole v) (inexact->exact (round v)))
  (new-part s on what (whole x) (whole y) (whole w) (whole h) #:type type #:ink (map whole ink) #:choices (if (equal? type "choice") '("One" "Two") '())))
(define (place-part s id x y w h)
  (define width (max board-step (min board-width (snap w))))
  (define height (max board-step (snap h)))
  (define left (max 0 (min (- board-width width) (snap x))))
  (define top (max 0 (snap y)))
  (for/fold ([s s]) ([k (in-list '(left top width height))] [v (in-list (list left top width height))]) (set-field s id k v)))
(define (called p)
  (case (thing-kind p)
    [(slip) (define line (first (append (string-split (thing-field p 'text) "\n") '("a slip")))) (if (> (string-length line) 40) (string-append (substring line 0 39) "…") line)]
    [(tray) "a table on the desk"]
    [(question) (thing-field p 'name)]
    [else (if (string=? "" (name-of p)) (format "a ~a" (part-word (part-what p))) (name-of p))]))
(define (set-part s id key v) (set-field s id key v))
(define (remove-part s id) (remove-thing s id))

;; Another name for a field or a kind of card, in every script and formula where it means this one
(define (give-name s id name)
  (define t (store-thing s id))
  (define old (name-of t))
  (define new (string-trim name))
  (define kind? (eq? 'sort (thing-kind t)))
  (define field? (and (not kind?) (equal? "field" (part-what t))))
  (define only? (and field? (= 1 (count (lambda (p) (and (equal? "field" (part-what p)) (same? old (name-of p)))) (store-things s 'part)))))
  (define (means? owner of)              ; whether a field's name there is this field's
    (define at (cond [(eq? of 'own) owner] [(eq? of 'other) #f] [(find-sort s of) => thing-id] [else #f]))
    (define f (and at (find-field s at old)))
    (or (and f (equal? id (thing-id f)))
        ;; a sort's script may name a field that is on one of its cards
        (and only? (or (eq? of 'other) at) #t)))
  (define ((new-name owner made) u)
    (define n (use-name u))
    (cond [kind? (define many? (same? n (string-append old "s")))
                 (and (or (same? n old) many?) (or (eq? 'kind (use-role u)) (not (find-field s owner n))) (not (member n made same?)) (if many? (string-append new "s") new))]
          [else (and (same? n old) (not (eq? 'kind (use-role u))) (or (memq (use-role u) '(made let)) (not (member n (remove* (list old) made same?) same?))) (means? owner (use-of u)) new)]))
  (for/fold ([s1 (set-field s id (if kind? 'name 'label) new)]) ([x (in-list (if (or kind? field?) (append (sorts s) (store-things s 'part)) '()))])
    (define owner (owner-of s x))
    (define key (if (and (eq? 'part (thing-kind x)) (equal? "field" (part-what x))) 'formula 'script))
    (define text (thing-field x key))
    (define uses
      (cond [(string=? "" text) '()]
            [(eq? key 'formula) (define f (parse-formula text)) (if (wrong? f) '() (formula-uses f))]
            [else (define r (read-script text (if (eq? 'sort (thing-kind x)) 'card 'button))) (if (trouble? r) '() (script-uses r))]))
    (define made (for/list ([u (in-list uses)] #:when (memq (use-role u) '(made let))) (use-name u)))
    (define after (replace-uses text uses (new-name owner made)))
    (if (string=? text after) s1 (set-field s1 (thing-id x) key after))))

;; The first place, from the top, where a part of this size covers no other
(define (free-place s id w h [taken '()])
  (define boxes (append taken (map part-box (parts-of s id))))
  (define (free? x y) (for/and ([b (in-list boxes)]) (match-define (list bx by bw bh) b) (or (<= (+ x w 8) bx) (<= (+ bx bw 8) x) (<= (+ y h 8) by) (<= (+ by bh 8) y))))
  (or (for*/first ([y (in-range 24 4000 8)] [x (in-list '(24 232 440))] #:when (and (<= (+ x w) (- board-width 16)) (free? x y))) (cons x y))
      (cons 24 (+ 24 (for/fold ([m 0]) ([b (in-list boxes)]) (max m (+ (second b) (fourth b))))))))

;; ---- what an assistant proposes ---------------------------------------------------------------------

(define (proposals s) (filter (lambda (p) (equal? "waiting" (thing-field p 'answer))) (store-things s 'proposal)))
(define (propose s author fields)
  (define-values (s* _) (add-thing s 'proposal (hash-set* fields 'answer "waiting" 'by author)))
  s*)
;; Answers why not, in words that an assistant can act on. What a script names may be another proposal that still waits, so that is no reason.
(define (propose-part s sort what name why #:author author #:type [type "text"] #:choices [choices '()] #:formula [formula ""] #:script [script ""])
  (define waiting (proposals s))
  (cond
    [(not (let ([t (store-thing s sort)]) (and t (eq? 'sort (thing-kind t))))) "There is no such kind of card."]
    [(not (member what '("field" "button" "words"))) "Only a field, a button or words can be proposed."]
    [(not (assoc type types)) "There is no such type of field."]
    [(string=? "" (string-trim name)) "It needs a name."]
    [(and (equal? what "field") (member name (append (map name-of (all-fields s sort)) (for/list ([p (in-list waiting)] #:when (and (equal? sort (thing-field p 'on)) (equal? "field" (part-what p)))) (thing-field p 'label))) same?)) "There is a field with this name, or one is proposed."]
    [(and (equal? what "field") (name-trouble s (thing "new" 'part (hasheq 'what "field" 'on sort)) name)) => values]
    [(and (equal? what "field") (equal? type "choice") (null? choices)) "A choice needs its list."]
    [(and (equal? what "field") (equal? type "formula") (parse-trouble formula)) => values]
    [(and (equal? what "button") (read-trouble script 'button)) => values]
    [else
     (define-values (w h) (usual-size what type))
     (match-define (cons x y) (free-place s sort w h (for/list ([p (in-list waiting)] #:when (and (equal? sort (thing-field p 'on)) (not (equal? "script" (part-what p))))) (part-box p))))
     (propose s author
              (hasheq 'on sort 'what what 'label name 'type type 'choices choices 'formula formula 'script script 'reason why 'left x 'top y 'width w 'height h))]))
(define (parse-trouble t) (define f (parse-formula t)) (and (wrong? f) (format "The formula: ~a" (wrong-words f))))
(define (read-trouble t where) (define r (read-script t where)) (and (trouble? r) (format "Line ~a of the script: ~a" (trouble-line r) (trouble-words r))))
;; target: a button or a kind of card. old: the lines that the new ones take the place of; "" to write them after what is there.
(define (propose-script s target old new why #:author author)
  (define t (store-thing s target))
  (cond
    [(not (and t (or (eq? 'sort (thing-kind t)) (equal? "button" (part-what t))))) "Only a button or a kind of card has a script."]
    [(not (one-place? (thing-field t 'script) old)) "The old lines are not there exactly once."]
    [(read-trouble (with-new (thing-field t 'script) old new) (if (eq? 'sort (thing-kind t)) 'card 'button)) => values]
    [else (propose s author (hasheq 'what "script" 'on target 'old old 'script new 'reason why))]))
(define (one-place? text old) (or (string=? "" old) (= 2 (length (string-split text old #:trim? #f)))))
(define (with-new text old new)
  (cond [(not (string=? "" old)) (string-replace text old new #:all? #f)] [(string=? "" (string-trim text)) new] [else (string-append (string-trim text #:left? #f) "\n" new)]))
;; Why it can't be accepted as things are now
(define (proposal-trouble s p)
  (define on (store-thing s (thing-field p 'on)))
  (define (line-of t) (and t (format "Line ~a: ~a" (trouble-line t) (trouble-words t))))
  (cond
    [(not on) "What it was for is gone."]
    [(equal? "script" (part-what p))
     (define text (thing-field on 'script))
     (if (one-place? text (thing-field p 'old)) (line-of (script-trouble s on (with-new text (thing-field p 'old) (thing-field p 'script)))) "The script was changed since.")]
    [(equal? "button" (part-what p)) (line-of (script-trouble s p (thing-field p 'script)))]
    [(equal? "field" (part-what p)) (or (name-trouble s p (thing-field p 'label)) (and (equal? "formula" (part-type p)) (formula-trouble s p (thing-field p 'formula))))]
    [else #f]))
(define (proposal-name s p) (if (equal? "script" (part-what p)) (format "a script for ~a" (name-of (store-thing s (thing-field p 'on)))) (thing-field p 'label)))
(define (accept s id)
  (define p (store-thing s id))
  (define (get k) (thing-field p k))
  (define done (set-field s id 'answer "accepted"))
  (cond [(proposal-trouble s p) => values]
        [(equal? "script" (part-what p)) (define on (store-thing s (get 'on))) (set-field done (thing-id on) 'script (with-new (thing-field on 'script) (get 'old) (get 'script)))]
        [else (define-values (s* _) (new-part done (get 'on) (part-what p) (get 'left) (get 'top) (get 'width) (get 'height) #:type (get 'type) #:label (string-trim (get 'label)) #:choices (get 'choices) #:formula (get 'formula) #:script (get 'script))) s*]))
(define (refuse s id) (set-field s id 'answer "refused"))

;; The stack as an assistant reads it: how it is made, and what is on the cards
(define (stack->jsexpr s request)
  (define (part p) (for/fold ([h (hasheq 'id (thing-id p) 'what (part-what p) 'name (name-of p))]) ([k (in-list '(type choices formula script))] #:when (case k [(type) (equal? "field" (part-what p))] [(choices) (equal? "choice" (part-type p))] [(formula) (equal? "formula" (part-type p))] [else (equal? "button" (part-what p))])) (hash-set h k (thing-field p k))))
  (define (told id) (map part (filter (lambda (p) (member (part-what p) '("field" "button" "words"))) (reading-order (parts-on s id)))))
  (hasheq 'request request
          'kinds (for/list ([t (in-list (sorts s))])
                   (hasheq 'id (thing-id t) 'name (name-of t) 'script (thing-field t 'script) 'parts (told (thing-id t))
                           'cards (for/list ([c (in-list (cards-of s (thing-id t)))])
                                    (hasheq 'title (card-title s (thing-id c)) 'values (for/hasheq ([f (in-list (fields-of s (thing-id c)))] #:unless (equal? "formula" (part-type f))) (values (string->symbol (name-of f)) (stored c f))) 'parts (told (thing-id c))))))
          'waiting (for/list ([p (in-list (proposals s))]) (hasheq 'name (thing-field p 'label) 'what (part-what p) 'script (thing-field p 'script)))))
