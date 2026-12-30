#lang racket/base
;; Formulas the other way round: a person types the result that is wanted, and this finds what would have to be typed instead. Each
;; way there changes one thing: the hours, or the rate, or the price of one part. A person chooses, since only they know which can give.
;;
;; Nothing here knows how a formula is built. It works the formula out for three values of the thing that may change. A result that goes
;; up or down evenly, or by a division, is known by those three, and so is the value that gives the wanted one. Where the formula bends, as at
;; an `if`, it tries again from there. No way is offered before the formula itself has given the wanted result with it.
;;
;; Sutherland's Sketchpad (1963) let a person state what must hold, and the program moved what could be moved. TK Solver (1982) did it for
;; equations: any of its variables could be the unknown one.
(require racket/contract/base racket/list racket/string "../base/things.rkt" "../base/formula.rkt" "model.rkt")
(provide
 (contract-out
  [struct way ([record string?] [field field?] [value any/c] [gives string?] [exact? boolean?] [refused (or/c #f string?)])]
  [ways-to (-> things? string? field? string? (or/c string? (listof way?)))]     ; or why what is wanted can't be a result
  [inputs-of (-> things? string? field? (listof (cons/c string? field?)))]
  [go-way (-> things? way? things?)]))

;; value: what the field of that record would hold. gives: the result with it, which is not exactly what was wanted where the value had to be
;; rounded. refused: why it can't be, though the sum would come out, or #f
(struct way (record field value gives exact? refused) #:transparent)

(define (go-way s w) (set-field s (way-record w) (field-key (way-field w)) (way-value w)))

;; ---- what a result depends on -----------------------------------------------------------------------

;; Each field that was typed, of this record or another, that the formula goes by, directly or through other formulas
(define (inputs-of s id f)
  (define seen (make-hash))
  (define (from id f)
    (define key (cons id (field-id f)))
    (cond [(hash-ref seen key #f) '()]
          [else
           (hash-set! seen key #t)
           (case (field-type f)
             [("formula") (append-map (lambda (names) (along (list id) names)) (field-paths s f))]
             [("rule") (append* (for*/list ([way (in-list (rule-ways f))] [c (in-list way)])
                                  (if (ref? c)
                                      (let ([asked (findf (lambda (x) (equal? (ref-what c) (field-id x))) (append-map (lambda (t) (table-fields s (thing-id t))) (tables s)))])
                                        (if asked (append-map (lambda (r) (from r asked)) (ref-records s id c)) '()))
                                      (append-map (lambda (names) (along (list id) names)) (paths-in s c)))))]
             [else (list (cons id f))])]))
  ;; `A of B` goes from B to A
  (define (along ids names)
    (append* (for/list ([id (in-list ids)])
               (define there (named-from s id (car names)))
               (cond [(not there) '()]
                     [(null? (cdr names)) (if (field? there) (from id there) '())]
                     [else (along (leads-to s id there) (cdr names))]))))
  (define all (from id f))
  (define-values (own others) (partition (lambda (p) (equal? id (car p))) all))
  (append own others))

;; ---- numbers, and days as numbers -------------------------------------------------------------------

(define (->number v) (cond [(rational? v) (exact v)] [(date->days v) => values] [else #f]))
(define (date-value? v) (and (string? v) (date->days v) #t))
(define (read-wanted words)
  (define t (string-trim words))
  (define n (string->number t 10 'number-or-false 'decimal-as-exact))
  (cond [(date->days t) t] [(rational? n) (exact n)] [else #f]))
(define (stored f x) (if (equal? "date" (field-type f)) (days->date x) (if (integer? x) x (exact->inexact x))))
;; As a person would write it: to the cent, and finer only below one. What it then gives is said beside it.
(define (rounded f x) (define parts (if (< (abs x) 1) 10000 100)) (if (equal? "date" (field-type f)) (round x) (/ (round (* parts x)) parts)))

;; ---- ways -------------------------------------------------------------------------------------------

(define most-inputs 60)
(define (ways-to s id f words)
  (define wanted (read-wanted words))
  (define (result-in s) (how-value (record-how s id f)))
  (define now (result-in s))
  (define goal (and wanted (->number wanted)))
  (cond
    [(not wanted) "That is no number and no date."]
    [(and (->number now) (not (eq? (date-value? now) (date-value? wanted)))) (if (date-value? now) "This result is a date, as 2027-03-18." "This result is a number.")]
    [(equal? goal (->number now)) "It is that already."]
    [else
     (define inputs (inputs-of s id f))
     (filter values
             (for/list ([in (in-list (take inputs (min most-inputs (length inputs))))])
               (define-values (record g) (values (car in) (cdr in)))
               (define (with v) (set-field s record (field-key g) v))
               (define (result v) (let ([r (result-in (with v))]) (and (eq? (date-value? r) (date-value? wanted)) (->number r))))
               (define (found v refused) (let ([r (result-in (with v))]) (way record g v (value->words r) (equal? goal (->number r)) refused)))
               (define held (thing-field (store-thing s record) (field-key g)))
               (case (field-type g)
                 [("number" "date")
                  (define x (solve (lambda (x) (result (stored g x))) goal (->number held) (equal? "date" (field-type g))))
                  (cond [(not x) #f]
                        [(and (equal? "date" (field-type g)) (not (<= 1 x 3650000))) #f]
                        [else
                         (define v (rounded g x))
                         (found (stored g v) (and (equal? "number" (field-type g)) (negative? v) (not (and (->number held) (negative? (->number held)))) "It would have to be below 0"))])]
                 [("yes-no") (let ([v (not (eq? held #t))]) (and (equal? goal (result v)) (found v #f)))]
                 [("choice") (let ([v (findf (lambda (c) (equal? goal (result c))) (remove held (field-choices g)))]) (and v (found v #f)))]
                 [else #f])))]))

;; x with (f x) = goal, or #f. f gives #f where there is no number.
(define (solve f goal start whole?)
  (define (near? y) (and y (<= (abs (- y goal)) (* 1/1000000 (add1 (abs goal))))))
  (define (tidy x) (if whole? (round x) (/ (round (* x 1000000000000)) 1000000000000)))
  (define steps (if whole? '(1 7 30) '(1 1/10 1/100 1/1000)))
  (define (from x)
    (let loop ([x x] [left 24] [steps steps])
      (define step (car steps))
      (define more (if (null? (cdr steps)) steps (cdr steps)))
      (define y (f x))
      (cond
        [(near? y) x]
        [(or (zero? left) (> (abs x) 1000000000000)) #f]
        [else
         (define-values (x2 x3) (values (+ x step) (+ x step step)))
         (define next (through x y x2 (f x2) x3 (f x3) goal))
         (and next (not (= next x)) (loop (tidy next) (sub1 left) more))])))
  (for/or ([x (in-list (remove-duplicates (filter values (list start (if whole? #f 1) (if whole? #f 100)))))]) (from x)))

;; The one curve (a + b x) / (c + d x) through three points: where does it reach the goal? Sums, products and quotients of a thing that
;; stands in them once are all such curves, and a straight line is one of them.
(define (through x1 y1 x2 y2 x3 y3 goal)
  (cond
    [(not (and y1 y2 y3)) #f]
    [(= goal y2) x2]
    [(or (= y1 y2) (= y2 y3) (= y1 y3)) #f]
    [else
     (define k (/ (* (- goal y1) (- y3 y2) (- x3 x1)) (* (- goal y2) (- y3 y1) (- x3 x2))))
     (and (not (= k 1)) (/ (- x1 (* k x2)) (- 1 k)))]))
