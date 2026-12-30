#lang racket/base
;; "Plan a Week": the search of plan.rkt beside the window, which stays alive meanwhile. What it finds opens as a what-if, each plan one of its own.
(require racket/contract/base racket/list racket/string (except-in "../../../rally/main.rkt" step-number) "../../../rally/objects.rkt" "../../../rally/forms.rkt"
         "../base/things.rkt" "model.rkt" "making.rkt" "book.rkt" "worlds.rkt" "plan.rkt" "week.rkt")
(provide (contract-out [planning-commands (-> worlds? (listof command?))]
                       [plan-week! (->* (worlds? wish?) (#:plans exact-positive-integer? #:steps exact-positive-integer?) any)]
                       [by-day! (-> book? wish? any)]
                       [planning? signal?]))

(define-record week-form
  [from "First day" (text-value) #:default "2027-03-15"]
  [room "Hours in a day" (text-value) #:default "6"]
  [which "Which are to be planned? A rule" (text-value #:lines 2) #:default "Status is not Done"]
  [first "Which come first? A rule, or nothing" (text-value #:lines 2 #:placeholder "Customer is Dana Whitlock") #:default ""]
  [hours "The field with the hours" (text-value) #:default "Hours"]
  [none "Hours for one that says none" (text-value) #:default "2"]
  [due "The field with the day it is due, or nothing" (text-value) #:default "Due"]
  [waits "The field for what it waits for, or nothing" (text-value) #:default "Waits for"]
  [into "The field for the day" (text-value) #:default "Planned for"]
  [plans "How many plans" (choice-value '("1" "2" "3")) #:default "1"])

;; The steps end every search, and the same way on every computer. The time is only for what nobody thought of. Memory needs no limit: the
;; search holds the one plan that it is trying, the best so far and those it found.
(define most-seconds 20)

(define planning? (signal #f))         ; a custodian while one is looking
(define (stop!) (define c (signal-peek planning?)) (when c (signal-set! planning? #f) (custodian-shutdown-all c)))

(define (plan-week! ws w #:plans [wanted 1] #:steps [limit 2000000])
  (define b (signal-peek (shown-book ws)))
  (define k (wish->week (now b) w))
  (cond
    [(signal-peek planning?) (off-because "A plan is being looked for already")]
    [(string? k) (off-because k)]
    [else
     (define c (make-custodian))
     (define finished (signal #f))
     (signal-observe! finished
       (lambda (o)
         (when (eq? c (signal-peek planning?))
           (signal-set! planning? #f)
           (custodian-shutdown-all c)
           (say! b #f)
           (cond [(outcome? o) (tell! ws b w k o wanted limit)]
                 [else (say! b (format "Stopped after ~a seconds, without knowing whether there is a plan." most-seconds))]))))
     (signal-set! planning? c)
     (say! b "Looking for a plan. Try, Stop Looking ends it.")
     (define looking
       (parameterize ([current-custodian c])
         (thread (lambda () (signal-post! finished (plan (week-jobs k) (week-days k) (week-room k) #:plans wanted #:steps limit))))))
     (void (thread (lambda () (unless (sync/timeout most-seconds looking) (signal-post! finished 'too-long)))))]))

(define (by-day! b w)           ; the records at the left stand under their days
  (define f (field-called (now b) (wish-table w) (wish-into w)))
  (when f (signal-set! (book-by b) (field-id f))))
(define (tell! ws b w k o wanted limit)
  (define notes (string-append* (map (lambda (n) (string-append " " n)) (week-notes k))))
  (define n (length (week-jobs k)))
  (define plans (filter pair? (outcome-plans o)))
  (define title (format "Week of ~a" (first (week-days k))))
  (define (open! name placed) (try-in-one! ws name (lambda (other) (change! other (format "Plan the ~a" (string-downcase title)) (lambda (s) (write-plan s w k placed))) (by-day! other w))))
  (define words
    (case (outcome-kind o)
      [(found) (cond [(< (length plans) wanted) (format "There ~a, and no other." (if (= 1 (length plans)) "is one plan" (format "are ~a plans" (length plans))))]
                     [(= 1 wanted) "This is a plan. It keeps to everything that you asked."]
                     [else (format "These are ~a plans. Each keeps to everything that you asked." wanted)])]
      [(none) (format "There is no such plan. ~a" (outcome-why o))]
      [else (format "Stopped after ~a steps, without knowing whether there is a plan. ~a" limit (if (pair? plans) (format "This is as far as it came: ~a of ~a." (length (first plans)) n) ""))]))
  (cond [(null? plans) (say! b (string-append words notes))]
        [else (for ([p (in-list (reverse plans))] [i (in-range (length plans) 0 -1)]) (open! (if (= 1 (length plans)) title (format "~a, plan ~a" title i)) p))
              (compare! ws #f)                                                  ; by its days, and not beside the file
              (say! (signal-peek (shown-book ws)) (string-append words notes))]))

(define (planning-commands ws)
  (list
   (command 'plan-week "Plan a Week…" #:help "Gives each record a day of the week, so that it is done before it is due, after what it waits for, and no day is too full. The plan opens as a what-if."
            #:takes (list (record-need week-form-record "Plan a week" #:done "Look for a Plan"))
            #:run (lambda (f)
                    (plan-week! ws (wish (signal-peek (book-table (worlds-file ws))) (string-trim (week-form-from f)) (week-form-room f) (week-form-which f) (week-form-first f) (week-form-hours f) (week-form-none f)
                                         (week-form-due f) (week-form-waits f) (week-form-into f))
                                #:plans (string->number (week-form-plans f)))))
   (command 'stop-planning "Stop Looking" #:help "Ends the search for a plan." #:enabled? (signal-map (lambda (c) (if c #t (off-because "No plan is being looked for"))) planning?)
            #:run (lambda () (stop!) (say! (signal-peek (shown-book ws)) "Stopped. Nobody knows whether there is a plan.")))))
