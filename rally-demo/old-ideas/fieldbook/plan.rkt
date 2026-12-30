#lang racket/base
;; Work into the days of a week: a search, tried day by day, with a limit on its steps, so that every computer gives the same answer. It says whether
;; it found a plan, showed that there is none, or stopped before it knew.
;;
;; Prolog was made for such a search, and Racket has it as Racklog: plan-racklog.rkt has this one in it. It takes the same steps and gives the same
;; answers, 150 to 1,000 times slower, so the program uses this.
(require racket/contract/base racket/list)
(provide
 (contract-out
  [struct job ([id any/c] [name string?] [hours (and/c rational? (>=/c 0))] [last natural/c] [after list?] [first? boolean?])]
  [struct outcome ([kind (or/c 'found 'none 'stopped)] [plans (listof (listof (cons/c any/c natural/c)))] [steps natural/c] [why (or/c #f string?)])]
  [in-order (-> (listof job?) (or/c string? (listof job?)))]
  [no-room (-> (listof job?) (listof string?) (and/c rational? positive?) (or/c #f string?))]
  [fits? (-> job? natural/c (listof rational?) list? (and/c rational? positive?) natural/c boolean?)]
  [first-until (-> (listof job?) list? natural/c)]
  [plan (->* ((listof job?) (listof string?) (and/c rational? positive?)) (#:plans exact-positive-integer? #:steps exact-positive-integer?) outcome?)]))
(define natural/c exact-nonnegative-integer?)

;; last: the number of the last day on which it may be done. after: the ids of those that have to be done before it, on the same day at the latest.
;; first?: it comes before all that are not, on the same day at the latest
(struct job (id name hours last after first?) #:transparent)
;; plans: each from an id to the number of a day. Of a search that stopped without one, the one that has the most work in it.
(struct outcome (kind plans steps why) #:transparent)

;; What has to be before something comes earlier in the list, then what comes first, then what is due first. Or why there is no such order.
(define (in-order given)
  (define jobs (with-what-they-wait-for given))
  (define ids (map job-id jobs))
  (let loop ([left (sort jobs (lambda (a b) (or (and (job-first? a) (not (job-first? b))) (and (eq? (job-first? a) (job-first? b)) (< (job-last a) (job-last b))))))] [done '()])
    (cond [(null? left) (reverse done)]
          [else
           (define next (findf (lambda (j) (andmap (lambda (a) (or (not (member a ids)) (memf (lambda (d) (equal? a (job-id d))) done))) (job-after j))) left))
           (if next (loop (remq next left) (cons next done)) (format "~a wait for each other." (apply string-append (add-between (map job-name (circle left)) ", " #:before-last " and "))))])))
;; What one of the first waits for is one of the first as well
(define (with-what-they-wait-for jobs)
  (define asked (append-map (lambda (j) (if (job-first? j) (job-after j) '())) jobs))
  (define new (for/list ([j (in-list jobs)]) (if (member (job-id j) asked) (struct-copy job j [first? #t]) j)))
  (if (equal? new jobs) jobs (with-what-they-wait-for new)))
(define (circle left)
  (define (next j) (findf (lambda (o) (member (job-id o) (job-after j))) left))
  (let loop ([j (first left)] [seen '()]) (cond [(memq j seen) (reverse (take seen (add1 (index-of seen j eq?))))] [else (loop (next j) (cons j seen))])))

;; What a sum already shows
(define (no-room jobs days room)
  (define (words n) (define x (/ (round (* 100 n)) 100)) (if (integer? x) (format "~a" x) (format "~a" (exact->inexact x))))
  (or (for/or ([j (in-list jobs)] #:when (> (job-hours j) room)) (format "~a needs ~a hours, and a day has ~a." (job-name j) (words (job-hours j)) (words room)))
      (for/or ([day (in-list days)] [i (in-naturals)])
        (define due (filter (lambda (j) (<= (job-last j) i)) jobs))
        (define hours (apply + (map job-hours due)))
        (and (> hours (* room (add1 i)))
             (if (= i (sub1 (length days))) (format "It is ~a hours of work, and the days have ~a." (words hours) (words (* room (add1 i))))
                 (format "By ~a, ~a hours have to be done, and there is room for ~a." day (words hours) (words (* room (add1 i)))))))))

(define (fits? j day used placed room from)
  (and (<= day (job-last j)) (<= (+ (list-ref used day) (job-hours j)) room) (or (job-first? j) (>= day from))
       (for/and ([a (in-list (job-after j))]) (define p (assoc a placed)) (or (not p) (<= (cdr p) day)))))
;; The day of the last of those that come first
(define (first-until jobs placed) (for/fold ([n 0]) ([j (in-list jobs)] #:when (job-first? j)) (define p (assoc (job-id j) placed)) (if p (max n (cdr p)) n)))
(define (add used day hours) (for/list ([u (in-list used)] [i (in-naturals)]) (if (= i day) (+ u hours) u)))

(define (plan jobs days room #:plans [wanted 1] #:steps [limit 2000000])
  (define ordered (in-order jobs))
  (define none (if (string? ordered) ordered (no-room jobs days room)))
  (cond
    [none (outcome 'none '() 0 none)]
    [else
     (define steps 0)
     (define found '())
     (define best '())
     (define (done kind) (outcome kind (if (and (null? found) (eq? kind 'stopped)) (list (reverse best)) (reverse found)) steps #f))
     (let/ec out
       (let loop ([left ordered] [used (map (lambda (_) 0) days)] [placed '()] [count 0])
         (when (> count (length best)) (set! best placed))
         (cond
           [(null? left) (set! found (cons (reverse placed) found)) (when (= wanted (length found)) (out (done 'found)))]
           [else
            (define j (car left))
            (define from (if (job-first? j) 0 (first-until ordered placed)))
            (for ([_ (in-list days)] [day (in-naturals)])
              (set! steps (add1 steps))
              (when (> steps limit) (out (done (if (null? found) 'stopped 'found))))
              (when (fits? j day used placed room from) (loop (cdr left) (add used day (job-hours j)) (cons (cons (job-id j) day) placed) (add1 count))))]))
       (if (null? found) (outcome 'none '() steps "Every way was tried.") (done 'found)))]))
