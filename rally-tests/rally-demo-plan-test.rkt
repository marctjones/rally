#lang racket/base
;; The search that puts work into the days of a week: every plan keeps to all that was asked, and Racket's Prolog comes to the same.
(require rackunit racket/list racket/runtime-path "../rally-demo/old-ideas/fieldbook/plan.rkt")
(define days '("Mon" "Tue" "Wed" "Thu" "Fri"))
(define (by-chance n tight)
  (define jobs (for/list ([i n]) (job i (format "~a" i) (* 1/2 (+ 1 (random 7))) (+ 1 (random 4)) (if (and (> i 0) (zero? (random 4))) (list (random i)) '()) (zero? (random 5)))))
  (values jobs (max 7/2 (* 1/2 (ceiling (* 2 tight (/ (apply + (map job-hours jobs)) 5)))))))
(define (kept? jobs room placed)
  (define (day j) (cdr (assv (job-id j) placed)))
  (and (= (length jobs) (length placed))
       (for/and ([d 5]) (<= (for/sum ([j jobs] #:when (= d (day j))) (job-hours j)) room))
       (for/and ([j jobs]) (and (<= (day j) (job-last j)) (for/and ([a (job-after j)]) (<= (cdr (assv a placed)) (day j)))))
       (for*/and ([a jobs] #:when (job-first? a) [b jobs] #:unless (job-first? b)) (<= (day a) (day b)))))
(define-runtime-path beside "../rally-demo/old-ideas/fieldbook/plan-racklog.rkt")
(define racklog-plan (with-handlers ([exn:fail? (lambda (_) #f)]) (dynamic-require 'racklog 'goal/c) (dynamic-require beside 'racklog-plan)))
(test-case "a plan keeps to all of it, and Racklog finds the same one in as many steps"
  (random-seed 11)
  (define kinds
    (for/list ([i 60])
      (define-values (jobs room) (by-chance (+ 4 (random 5)) (list-ref '(13/10 21/20 49/50) (modulo i 3))))
      (define o (plan jobs days room #:plans 3 #:steps 50000))
      (when (eq? 'found (outcome-kind o)) (for ([p (outcome-plans o)]) (check-true (kept? (in-order jobs) room p))) (check-false (check-duplicates (outcome-plans o))))
      (when racklog-plan
        (define one (plan jobs days room #:steps 2000))
        (define two (racklog-plan jobs days room #:steps 2000))
        (cond [(no-room jobs days room) (check-not-equal? (outcome-kind two) 'found)]
              [else (check-equal? (outcome-kind one) (outcome-kind two)) (check-equal? (outcome-steps one) (outcome-steps two)) (unless (eq? 'stopped (outcome-kind one)) (check-equal? (outcome-plans one) (outcome-plans two)))]))
      (outcome-kind o)))
  (check-true (and (memq 'found kinds) (memq 'none kinds) #t)))
(test-case "why there is none, and what there is when it stops"
  (define (j id hours last after) (job id (format "J~a" id) hours last after #f))
  (check-equal? (outcome-why (plan (list (j 1 5 4 '())) days 4)) "J1 needs 5 hours, and a day has 4.")
  (check-equal? (outcome-why (plan (list (j 1 3 0 '()) (j 2 3 0 '())) days 4)) "By Mon, 6 hours have to be done, and there is room for 4.")
  (check-equal? (outcome-why (plan (list (j 1 1 4 '(2)) (j 2 1 4 '(1))) days 4)) "J1 and J2 wait for each other.")
  (check-equal? (outcome-why (plan (for/list ([i 7]) (j i 3 4 '())) days 5)) "Every way was tried." "seven of three hours, and a day has room for one")
  (define o (plan (for/list ([i 9]) (j i 3 4 '())) days 6 #:steps 4))
  (check-equal? (list (outcome-kind o) (length (first (outcome-plans o)))) '(stopped 3)))
