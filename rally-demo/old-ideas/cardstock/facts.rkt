#lang racket/base
;; What a loose slip says, as facts that an assistant proposes: "Customer: Ana", from the words "for Ana" on the slip. A person accepts each by
;; itself, and the accepted ones of a slip stand on one card. The slip stays, and a card's facts keep the words that they came from.
;;
;; What can be checked is checked here and not left to a model: the quoted words have to be on the slip, a text has to stand in them, or be the one
;; name in the stack that they mean, and an amount, a day or a choice has to be one. That a day or a choice means what the words say, a person sees.
;;
;;   fact     slip, on (a field's id), value, words, answer ("waiting", "accepted" or "refused"), by; card once it is accepted
(require racket/contract/base racket/list racket/string "../base/things.rkt" (only-in "../base/formula.rkt" date->days) "model.rkt" (only-in "asking.rkt" likely-link))
(provide
 (contract-out
  [propose-fact (-> things? id/c id/c string? string? #:author string? (or/c things? string?))]
  [waiting-facts (->* (things?) ((or/c #f id/c)) (listof thing?))]
  [fact-name (-> things? thing? string?)]
  [fact-note (-> things? thing? (or/c #f string?))]
  [fact-trouble (-> things? thing? (or/c #f string?))]
  [fact-marks (-> things? id/c (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)))]
  [accept-fact (-> things? id/c (or/c things? string?))]
  [refuse-fact (-> things? id/c things?)]
  [card-sources (-> things? id/c (listof string?))]
  [slips->jsexpr (-> things? (listof id/c) (listof hash?))]))

(define (facts s) (store-things s 'fact))
(define (slip-of s id) (define t (store-thing s id)) (and t (eq? 'slip (thing-kind t)) t))
(define (field-of s id) (define t (store-thing s id)) (and t (eq? 'part (thing-kind t)) (equal? "field" (part-what t)) t))
(define (plain t) (string-foldcase (string-normalize-spaces t)))
;; Where words stand in a text, or #f. A line's end counts as a space.
(define (place-of words text)
  (define found (regexp-match-positions (pregexp (string-append "(?i:" (string-join (map regexp-quote (string-split words)) "\\s+") ")")) text))
  (and found (car found)))

(define (propose-fact s slip-id field-id value words #:author author)
  (define slip (slip-of s slip-id))
  (define f (field-of s field-id))
  (define v (string-trim value))
  (cond
    [(not slip) "There is no such slip."]
    [(not (and f (let ([on (store-thing s (thing-field f 'on))]) (and on (eq? 'sort (thing-kind on)))))) "There is no such field on a kind of card."]
    [(equal? "formula" (part-type f)) (format "~a is worked out, so no slip says it." (name-of f))]
    [(string=? "" (string-trim words)) "It needs the words of the slip that say it."]
    [(not (place-of words (thing-field slip 'text))) "These words are not on the slip. Quote them exactly as they stand there, in one piece."]
    [(findf (lambda (t) (and (equal? slip-id (thing-field t 'slip)) (equal? field-id (thing-field t 'on)) (not (equal? "refused" (thing-field t 'answer))))) (facts s)) (format "A fact for ~a from this slip is there already." (name-of f))]
    [(findf (lambda (t) (and (equal? slip-id (thing-field t 'slip)) (equal? field-id (thing-field t 'on)) (equal? (plain v) (plain (thing-field t 'value))))) (facts s)) "The person has refused this."]
    [(value-trouble f v) => values]
    [(and (member (part-type f) '("text" "long")) (not (said? s v words))) "A text has to stand in the quoted words, or be the one name on a card here that they mean."]
    [else (define-values (s* _) (add-thing s 'fact (hasheq 'slip slip-id 'on field-id 'value (full-name s f v) 'words (string-trim words) 'answer "waiting" 'by author))) s*]))
(define (value-trouble f v)
  (cond [(string=? "" v) "It needs a value. Leave out what the slip doesn't say."]
        [(text-trouble f v) => (lambda (t) (format "~a takes: ~a." (name-of f) t))]
        [(and (equal? "yes-no" (part-type f)) (not (member v '("yes" "no") string-ci=?))) (format "~a takes yes or no." (name-of f))]
        [(and (equal? "choice" (part-type f)) (not (member v (thing-field f 'choices '()) string-ci=?))) (format "~a takes one of: ~a." (name-of f) (string-join (thing-field f 'choices '()) ", "))]
        [else #f]))
;; In a field that says the same as one of another kind, such as Customer and Name, a short name is written out when it can mean only one:
;; Ana as Ana Lopez. The two would not be found together otherwise, and a person sees that it was done.
(define (full-name s f v)
  (define on (thing-field f 'on))
  (define fields (for*/list ([k (in-list (sorts s))] [l (in-value (likely-link s on (thing-id k)))] #:when (and l (equal? (car l) (thing-id f))) [id (in-list (list (car l) (cdr l)))]) (store-thing s id)))
  (define known (remove-duplicates (for*/list ([g (in-list fields)] [c (in-list (cards-of s (thing-field g 'on)))] [t (in-value (format "~a" (stored c g)))] #:unless (string=? "" t)) t) #:key plain))
  (define short (whole-words (plain v)))
  (define meant (if (null? short) '() (filter (lambda (t) (andmap (lambda (w) (member w (whole-words (plain t)))) short)) known)))
  (if (= 1 (length meant)) (car meant) v))
(define (whole-words t) (regexp-match* #px"(?:\\p{L}|\\p{N})+" t))
;; The value stands in the words, or it is the only one in the stack that has them all in it: Ana for Ana Lopez
(define (said? s v words) (or (string-contains? (plain words) (plain v)) (equal? (list (plain v)) (known-as s v words))))
(define (known-as s v words)
  (define meant (filter (lambda (w) (member w (whole-words (plain words)))) (whole-words (plain v))))       ; those of the name that are quoted
  (if (null? meant) '()
      (remove-duplicates
       (for*/list ([k (in-list (sorts s))] [f (in-list (fields-of s (thing-id k)))] #:when (equal? "text" (part-type f)) [c (in-list (cards-of s (thing-id k)))]
                   [t (in-value (plain (stored c f)))] #:when (andmap (lambda (w) (member w (whole-words t))) meant)) t))))

(define (waiting-facts s [slip #f])
  (filter (lambda (t) (and (equal? "waiting" (thing-field t 'answer)) (slip-of s (thing-field t 'slip)) (field-of s (thing-field t 'on)) (or (not slip) (equal? slip (thing-field t 'slip))))) (facts s)))
(define (fact-name s t) (define f (field-of s (thing-field t 'on))) (format "~a: ~a" (if f (name-of f) "A field that is gone") (thing-field t 'value)))
;; What a person should look at twice: where the value is not what stands on the slip
(define (fact-note s t)
  (define v (thing-field t 'value))
  (and (not (string-contains? (plain (thing-field t 'words)) (plain v)))
       (format "“~a” was taken as ~a." (thing-field t 'words) (if (date->days v) (format "~a, a ~a" v (weekday v)) v))))
(define (written-day d)
  (define (two n) (if (< n 10) (format "0~a" n) (number->string n)))
  (format "~a-~a-~a" (date-year d) (two (date-month d)) (two (date-day d))))
(define (weekday d) (list-ref '("Wednesday" "Thursday" "Friday" "Saturday" "Sunday" "Monday" "Tuesday") (modulo (date->days d) 7)))
(define (fact-trouble s t)
  (define f (field-of s (thing-field t 'on)))
  (define slip (slip-of s (thing-field t 'slip)))
  (cond [(not f) "Its field is gone."] [(not slip) "Its slip is gone."] [(not (place-of (thing-field t 'words) (thing-field slip 'text))) "The slip was changed since."] [else (value-trouble f (string-trim (thing-field t 'value)))]))
(define (fact-marks s slip)
  (define text (thing-field (store-thing s slip) 'text))
  (sort (remove-duplicates (filter-map (lambda (t) (place-of (thing-field t 'words) text)) (waiting-facts s slip))) < #:key car))

;; The first of a slip that is accepted makes the card, and the others of that kind go to the same one
(define (accept-fact s id)
  (define t (store-thing s id))
  (cond
    [(fact-trouble s t) => values]
    [else
     (define f (field-of s (thing-field t 'on)))
     (define sort (thing-field f 'on))
     (define there (for/or ([o (in-list (facts s))]) (define c (thing-field o 'card #f)) (and c (equal? (thing-field t 'slip) (thing-field o 'slip)) (let ([k (card-sort s c)]) (and k (equal? sort (thing-id k)))) c)))
     (define-values (s1 card) (if there (values s there) (add-card s sort)))
     (define v (string-trim (thing-field t 'value)))
     (define value (if (equal? "choice" (part-type f)) (findf (lambda (c) (string-ci=? c v)) (thing-field f 'choices '())) (text->value f v)))
     (set-field (set-field (set-value s1 card f value) id 'answer "accepted") id 'card card)]))
(define (refuse-fact s id) (set-field s id 'answer "refused"))
(define (card-sources s card)
  (for/list ([t (in-list (facts s))] #:when (equal? card (thing-field t 'card #f))) (format "~a, from “~a”, read by ~a" (fact-name s t) (thing-field t 'words) (thing-field t 'by))))

;; For an assistant: only the slips that a person gave it. written: the day on which it was, since Friday means the one after that
(define (slips->jsexpr s ids)
  (for/list ([id (in-list ids)] #:when (slip-of s id))
    (define t (slip-of s id))
    (define day (written-day (seconds->date (quotient (store-value s id 'order) 1000000))))
    (hasheq 'id id 'text (thing-field t 'text) 'written day 'weekday (weekday day)
            'facts (for/list ([f (in-list (facts s))] #:when (equal? id (thing-field f 'slip))) (hasheq 'fact (fact-name s f) 'answer (thing-field f 'answer))))))
