#lang racket/base
;; The transaction in progress (layer 1; docs/DESIGN.md §5), below signal.rkt and invoker.rkt, which both need it: the invoker makes every
;; call a transaction, and signals are what a transaction holds back.
;;
;;   (call-as-transaction thunk)        runs thunk as a transaction: what changes in it is told once, when the outermost one ends,
;;                                      also when thunk raises or jumps out
;;   (pending-changes)                  the table that changes are marked in while a transaction is in progress, else #f
;;   (call-outside-transaction thunk)   for a loop that turns inside a transaction (a call that waits for a dialog's answer): tells what
;;                                      is pending, runs thunk with no transaction, and then the transaction goes on, with nothing pending
;;   (set-settle! proc)                 signal.rkt's: (proc table) tells the observers of what is marked in the table
;;
;; The state is each thread's own, and in no parameter: what a transaction's body starts for later (a timer, a thread, a window's events)
;; has the body's parameters, and would be in a transaction that is over (rally #750, #683). A thread cell that is not preserved is
;; neither inherited nor captured, and costs a call less than a parameter does.
(require (only-in "owner.rkt" owner-behind))
(provide call-as-transaction pending-changes call-outside-transaction set-settle!
         ;; for the invoker, which has a dynamic-wind of its own round every call: (new-transaction) is #f inside a transaction
         new-transaction open-transaction! close-transaction! tell-pending! in-transaction?)

;; changes: #f until something changed, then what signal.rkt keeps there
;; behind?: whether an owner's code set off one of the changes. The observers then hear as set off by an owner too, though its call
;;          has returned by then: what a part has the program's code do is never the person's (paste-check.rkt)
(struct batch ([changes #:mutable] [behind? #:mutable]))
(define open (make-thread-cell #f))
(define settle! void)
(define (set-settle! proc) (set! settle! proc))

(define (pending-changes)
  (define b (thread-cell-ref open))
  (and b
       (begin
         (unless (batch-behind? b) (when (owner-behind) (set-batch-behind?! b #t)))
         (or (batch-changes b)
             (let ([p (make-hasheq)]) (set-batch-changes! b p) p)))))
(define (tell! b)
  (define p (batch-changes b))
  (when p
    (set-batch-changes! b #f)
    (cond [(batch-behind? b) (set-batch-behind?! b #f) (parameterize ([owner-behind #t]) (settle! p))]
          [else (settle! p)])))

;; At the end of a call inside a transaction: what is pending is told now, so that the code that made the call goes on with what
;; the call changed (a control that reports a choice, and then goes by its bound value). The transaction goes on.
(define (tell-pending!)
  (define b (thread-cell-ref open))
  (when (and b (batch-changes b)) (tell! b)))
(define (in-transaction?) (and (thread-cell-ref open) #t))
(define (new-transaction) (and (not (thread-cell-ref open)) (batch #f #f)))
;; on the way into the body, also by a jump back into it
(define (open-transaction! b) (unless (thread-cell-ref open) (thread-cell-set! open b)))
;; on the way out, once after the body and once more in case it was left by a raise or a jump. It is over before the observers
;; hear: what they change is a transaction of each one's own (the invoker's)
(define (close-transaction! b)
  (when (eq? (thread-cell-ref open) b)
    (thread-cell-set! open #f)
    (tell! b)))

(define (call-as-transaction thunk)
  (define b (new-transaction))
  (if b
      ;; a body that raises, or jumps out, has still changed what it set before that: the observers hear of it
      (dynamic-wind (lambda () (open-transaction! b))
                    (lambda () (begin0 (thunk) (close-transaction! b)))
                    (lambda () (close-transaction! b)))
      (thunk)))

(define (call-outside-transaction thunk)
  (define b (thread-cell-ref open))
  (cond
    [(not b) (thunk)]
    [else
     (dynamic-wind (lambda () (thread-cell-set! open #f))
                   (lambda ()
                     (tell! b)
                     (thunk))
                   (lambda () (thread-cell-set! open b)))]))
