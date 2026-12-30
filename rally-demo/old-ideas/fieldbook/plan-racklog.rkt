#lang racket/base
;; The search of plan.rkt in Racklog, Racket's Prolog, to hold the two against each other. The program doesn't use it. Racklog is a package that
;; the full Racket has and the minimal one hasn't.
;;
;; It says what a plan is: each job has a day among the days that fits what is placed already. Racklog does the trying and the going back. The
;; same limit on the steps ends a search that would take too long.
(require racket/contract/base racklog "plan.rkt")
(provide (contract-out [racklog-plan (->* ((listof job?) (listof string?) (and/c rational? positive?)) (#:steps exact-positive-integer?) outcome?)]))

(define (racklog-plan jobs days room #:steps [limit 2000000])
  (define ordered (in-order jobs))
  (define steps 0)
  (define numbers (for/list ([_ (in-list days)] [i (in-naturals)]) i))
  (let/ec out
    (define (tried!) (set! steps (add1 steps)) (when (> steps limit) (out (outcome 'stopped '() steps #f))))
    (define (add used day hours) (for/list ([u (in-list used)] [i (in-naturals)]) (if (= i day) (+ u hours) u)))
    (define %planned
      (%rel (j js used used2 placed placed2 the-plan day)
        (('() used placed placed))
        (((cons j js) used placed the-plan)
         (%member day numbers)
         (%is #t (begin (tried!) (fits? j day used placed room (first-until ordered placed))))
         (%is used2 (add used day (job-hours j)))
         (%is placed2 (cons (cons (job-id j) day) placed))
         (%planned js used2 placed2 the-plan))))
    (define r (%which (the-plan) (%planned ordered (map (lambda (_) 0) days) '() the-plan)))
    (if r (outcome 'found (list (reverse (cdar r))) steps #f) (outcome 'none '() steps "Every way was tried."))))
