#lang racket/base
;; The history list (#206): the changes that led to what is shown, newest first, and a button that undoes the one chosen,
;; whoever made it and whatever came after.
;;
;;   (define chosen (signal #f))
;;   (row (text-view document #:grow 1 #:overlay (history-marks document chosen) ...)
;;        (history-list document #:chosen chosen #:on-choose (lambda (step) (signal-set! chosen step))
;;                      #:on-undo (lambda (step) (undo! step))))
;;
;; What it shows is an editor state, or for other data a pair of a history and the current value, or a signal of either.
;; Undoing a step takes with it the later ones that build on it. The list marks those when a step is chosen, and the
;; button counts them, so nothing goes unsaid. #:on-undo has to undo them too: undo-at-transaction or history-undo-at with
;; #:dependents 'with.
;;
;;   (undo-step-button document step #:on-undo undo!)    that button by itself, beside a program's message
;;   (history-marks document chosen)                     a text view's #:overlay: what the button would take away
;;   (mark-places places)                                one that marks any places
(require racket/contract/base racket/list "../main.rkt" "../draw.rkt" "../editor.rkt" "../element.rkt" "words.rkt" "private/parts.rkt" "private/steps.rkt")
(provide history-list undo-step-button
         (contract-out
          [history-marks (-> (or/c editor-state? signal?) (or/c #f step/c signal?) signal?)]
          [mark-places (-> (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?)) (-> gfx? procedure? any))]))

;; What undoing the step now would do, with those that build on it, as a signal; #f when it is undone or gone.
(define (plan-signal now step)
  (signal-map (lambda (v id) (and id (plan-of v id))) now step #:equal? eq?))
(define (undoes? plan) (and plan (undo-plan-change plan) #t))

(define undo-step-button
  (control-procedure 'undo-step-button button-type #:without '(action)
    (properties [on-undo #f #:required #:contract (takes/c (-> step/c any))])
    (lambda (opts pass current step)
      (define on-undo (hash-ref opts '#:on-undo))
      (define chosen (->signal step))
      (define plan (plan-signal (->signal current) chosen))
      (pass button
            (signal-map (lambda (p)
                          (define n (if p (length (undo-plan-steps p)) 1))
                          (if (= n 1) (kit-word 'undo) (kit-word 'undo-count (number->string n))))
                        plan)
            #:enabled? (signal-map undoes? plan)
            #:action (lambda () (when (undoes? (signal-peek plan)) (on-undo (signal-peek chosen))))))))

(define history-list
  (control-procedure 'history-list stack-type #:without '(orientation)
    (properties [on-undo #f #:required #:contract (takes/c (-> step/c any))]
                [chosen #f #:contract (or/c #f step/c signal?)]
                [on-choose #f #:contract (or/c #f (takes/c (-> step/c any)))]
                [queue #f #:contract (or/c #f undo-queue?)]
                [who source-name #:contract (takes/c (-> any/c string?))]
                [when #f #:contract (or/c #f (takes/c (-> real? string?)))])
    (lambda (opts pass current)
      (define-values (queue who time-of) (values (hash-ref opts '#:queue) (hash-ref opts '#:who) (hash-ref opts '#:when)))
      (define now (->signal current))
      (define-values (chosen choose!) (choosing (hash-ref opts '#:chosen) (hash-ref opts '#:on-choose)))
      (define plan (plan-signal now chosen))
      (define rows
        (signal-map
         (lambda (v p)
           (define h (history-in v))
           (define going (for/hasheqv ([id (in-list (if p (undo-plan-steps p) '()))]) (values id #t)))
           (list-source (history-steps h #:queue queue)
                        #:label (lambda (id) (step-label h id))
                        #:icon (lambda (id) (and (hash-has-key? going id) 'arrow-undo))
                        #:cells (lambda (id)
                                  (cons (who (history-node-source h id))
                                        (if time-of (list (time-of (history-node-time h id))) '())))))
         now plan #:equal? eq?))
      ;; what the button's count does not say
      (define (note p)
        (cond [(not p) ""]
              [(not (undoes? p)) (kit-word 'in-the-way)]
              [else (case (length (undo-plan-dependents p))
                      [(0) ""] [(1) (kit-word 'one-goes-too)]
                      [else => (lambda (n) (kit-word 'some-go-too (number->string n)))])]))
      (pass column #:role 'group #:name (kit-word 'changes) #:gap 8
            (list-view #:source rows #:selected chosen #:on-select choose! #:grow 1 #:name (kit-word 'changes) #:empty (kit-word 'no-changes)
                       #:columns (append (list (list (kit-word 'change) #f) (list (kit-word 'who) 110))
                                         (if time-of (list (list (kit-word 'when) 90)) '())))
            (row #:gap 10 #:align 'center
                 (text (signal-map note plan) #:grow 1 #:wrap? #t #:live 'polite #:style-class 'secondary)
                 (undo-step-button now chosen #:on-undo (hash-ref opts '#:on-undo)))))))

;; Drawn over the text, so faint that it is read through; where a step only took something out, a line stands.
(define ((mark-places places) g where)
  (define color (theme-color (current-theme) 'accent))
  (for ([p (in-list places)])
    (cond
      [(= (car p) (cdr p))
       (define r (where (car p)))
       (when r (fill-rect! g color (- (rect-x r) 1) (rect-y r) 2 (rect-h r)))]
      [else
       (for ([r (in-list (where (car p) (cdr p)))])
         (fill-rect! g (color-with-alpha color 0.25) (rect-x r) (rect-y r) (rect-w r) (rect-h r)))])))

(define (history-marks current step)
  (signal-map (lambda (p)
                (define places (if (undoes? p) (change-places (undo-plan-change p)) '()))
                (and (pair? places) (mark-places places)))
              (plan-signal (->signal current) (->signal step)) #:equal? eq?))
