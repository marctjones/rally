#lang racket/base
;; Two copies of a file that were worked on apart, brought together again: each file is a work of things (things.rkt) with its steps.
;;
;; The steps that both have from the start on lead to what both once were. What only the other copy changed since is taken over. What both
;; changed, each to something else, stays as it is here and is given back as a clash, for a person to choose.
;;
;;   (bring-together ours theirs)   ->   the value with what came from theirs, how many steps were new there, and the clashes
;;
;;   (bring-values base ours theirs who)   the same for two values and the one from which both came. who tells the author of a change in theirs
;;
;; It is one step for the program to make, since Work can't put steps of another copy into its own list. So a clash that was settled
;; is found again when the same copy comes a second time.
(require racket/contract/base racket/list "../../../rally/work.rkt" "things.rkt" "past.rkt")
(provide
 (contract-out
  [struct clash ([id string?] [field (or/c #f symbol?)] [ours any/c] [theirs any/c] [author any/c])]
  [bring-together (-> work? work? (values things? exact-nonnegative-integer? (listof clash?)))]
  [bring-values (-> things? things? things? (-> string? (or/c #f symbol?) any/c) (values things? (listof clash?)))]))

;; field: #f where one copy removed the thing and the other changed it. ours, theirs: what the field holds, or the entry, and 'absent for
;; what is not there. author: who changed it in the other copy
(struct clash (id field ours theirs author) #:transparent)

(define (bring-together ours theirs)
  (define-values (mine others) (values (reverse (work->steps-data ours)) (reverse (work->steps-data theirs))))
  (define shared (let loop ([a mine] [b others] [n 0]) (if (and (pair? a) (pair? b) (equal? (car a) (car b))) (loop (cdr a) (cdr b) (add1 n)) n)))
  (define new (- (length others) shared))
  (define base (value-after theirs shared))
  (define (who id field)
    (for/first ([m (in-list (work-past theirs))] #:when (if field (moment-changed? m id field) (member id (moment-touched m)))) (moment-author m)))
  (define-values (value clashes) (bring-values base (work-value ours) (work-value theirs) who))
  (values value new clashes))
(define (bring-values base us them who)
  (define-values (value clashes)
    (for/fold ([v us] [clashes '()]) ([id (in-list (remove-duplicates (append (hash-keys base) (hash-keys them))))])
      (define-values (b o t) (values (hash-ref base id 'absent) (hash-ref us id 'absent) (hash-ref them id 'absent)))
      (cond
        [(or (equal? t b) (equal? t o)) (values v clashes)]
        [(equal? o b) (values (if (eq? t 'absent) (hash-remove v id) (hash-set v id t)) clashes)]
        [(or (eq? t 'absent) (eq? o 'absent)) (values v (cons (clash id #f o t (who id #f)) clashes))]
        [else
         (for/fold ([v v] [clashes clashes]) ([k (in-list (remove-duplicates (append (hash-keys t) (if (hash? b) (hash-keys b) '()))))])
           (define-values (fb fo ft) (values (if (hash? b) (hash-ref b k 'absent) 'absent) (hash-ref o k 'absent) (hash-ref t k 'absent)))
           (cond [(or (equal? ft fb) (equal? ft fo)) (values v clashes)]
                 [(equal? fo fb) (values (hash-update v id (lambda (e) (if (eq? ft 'absent) (hash-remove e k) (hash-set e k ft)))) clashes)]
                 [else (values v (cons (clash id k fo ft (who id k)) clashes))]))])))
  (values value (sort clashes string<? #:key (lambda (c) (format "~a ~a" (clash-id c) (clash-field c))))))

;; What a work was after the first n of the steps that stand. They are written without those that were taken back, and so read
(define (value-after w n)
  (define clean (work-restart w (work-value w) #:steps (work->steps-data w)))
  (define past (work-past clean))
  (if (null? past) (work-value w)
      (let ([at (- (length past) n)]) (cond [(<= at 0) (work-value w)] [else (moment-before (list-ref past (sub1 at)))]))))
