#lang racket/base
;; What failed in the application's code, for a person to choose what comes next (layer 1; rally #656). The windows go on at once, as they always do:
;; the call answers its default, an element shows without what its hook would have given. What failed is kept, and somebody may have it run again later.
;;
;;   (make-failure-log #:otherwise invoker)      keeps failures. failure-log-invoker: an invoker to set, which calls through `otherwise` (guarded-invoker,
;;                                            which logs what was raised) and notes what goes wrong
;;   (failure-log-failures r)                    a signal: the failures nobody has dealt with, the oldest first, at most `most-kept`
;;   (call-retryable thunk)                   runs thunk, and says that it may be run again from its start when something in it raises. What was done
;;                                            before the raise was done, so only the code's author can say so
;;   (failure-retryable? f)                   whether there is something to run again: what call-retryable ran, or an element's own drawing or layout,
;;                                            which Rally runs again whenever it likes
;;   (failure-retry! r f)  (failure-skip! r f)   either deals with f. A second failure comes back as a new one
;;   (failure-fault f)                        whose code was at fault, as far as anyone can tell: an owner, or #f for the program (fault-owner, invoker.rkt)
;;   failure-raised  failure-invocation       what was raised (an exception, or any other value), and whose code was called for what
;;
;; A hook that fails in each frame is one failure, and one that was skipped is not offered again for that element.
;; What an owner's code raised can be run again only while the owner is there. A call that was ended (a break) is no failure.
(require "../base/contract.rkt" racket/list "element.rkt" "invoker.rkt" "owner.rkt" "signal.rkt")
(provide
 (contract-out
  [make-failure-log (->* () (#:otherwise invoker/c) failure-log?)]
  [failure-log? (-> any/c boolean?)]
  [failure-log-invoker (-> failure-log? invoker/c)]
  [failure-log-failures (-> failure-log? signal?)]
  [call-retryable (-> (-> any) any)]
  [failure? (-> any/c boolean?)]
  [failure-raised (-> failure? any/c)]
  [failure-invocation (-> failure? invocation?)]
  [failure-fault (-> failure? (or/c #f owner?))]
  [failure-retryable? (-> failure? boolean?)]
  [failure-retry! (-> failure-log? failure? void?)]
  [failure-skip! (-> failure-log? failure? void?)]))

(define most-kept 20)

;; again: a thunk, 'element for a hook of one, or #f
(struct failure (raised invocation again))
;; all: a box of the failures, the newest first, which any thread may add to. news: a signal posted to when it changed. failures: the signal that is given
;; out. skipped: element -> the names of its hooks that are not offered any more, held weakly
(struct failure-log (all news failures skipped [invoker #:mutable]))

(define (make-failure-log #:otherwise [otherwise guarded-invoker])
  (define news (signal #f #:equal? eq?))
  (define all (box '()))
  (define shown (signal '()))
  (define r (failure-log all news (computed (lambda () (signal-ref shown))) (make-weak-hasheq) #f))
  (signal-observe! news (lambda (_) (signal-set! shown (reverse (unbox all)))))
  (set-failure-log-invoker! r
    (lambda (thunk default i)
      (otherwise (lambda ()
                   (with-handlers ([(lambda (e) (not (exn:break? e))) (lambda (e) (note! r e i) (raise e))])
                     ;; what a call around this one may run again is not this one's
                     (with-continuation-mark again-key #f (call-with-values thunk values))))
                 default i)))
  r)

(define again-key (make-continuation-mark-key 'again))
(define (call-retryable thunk) (with-continuation-mark again-key thunk (thunk)))

(define (hook? i) (and (memq (invocation-kind i) '(layout paint semantics)) (element? (invocation-element i))))
(define (note! r e i)
  (define again
    (cond [(hook? i) 'element]
          [(exn? e) (continuation-mark-set-first (exn-continuation-marks e) again-key #f)]
          [else #f]))
  (define f (failure e i again))
  (unless (and (hook? i) (memq (invocation-name i) (hash-ref (failure-log-skipped r) (invocation-element i) '())))
    (change! r (lambda (all)
                 (cond [(and (hook? i) (ormap (lambda (o) (same-hook? (failure-invocation o) i)) all)) all]
                       [(>= (length all) most-kept) (cons f (take all (sub1 most-kept)))]
                       [else (cons f all)])))))
(define (same-hook? a b)
  (and (eq? (invocation-element a) (invocation-element b)) (eq? (invocation-name a) (invocation-name b))))

(define (change! r proc)
  (define b (failure-log-all r))
  (let loop ()
    (define before (unbox b))
    (define after (proc before))
    (cond [(eq? before after) (void)]
          [(box-cas! b before after) (signal-post! (failure-log-news r) (box #t))]
          [else (loop)])))
;; -> whether it was still there to be dealt with
(define (take! r f)
  (define there? (and (memq f (unbox (failure-log-all r))) #t))
  (change! r (lambda (all) (if (memq f all) (remq f all) all)))
  ;; at once for who asked, not at the next turn
  (signal-set! (failure-log-news r) (box #t))
  there?)

(define (failure-fault f) (fault-owner (failure-raised f) (failure-invocation f)))
(define (failure-owner f) (invocation-owner (failure-invocation f)))
(define (failure-retryable? f)
  (and (failure-again f) (not (and (failure-owner f) (owner-closed? (failure-owner f)))) #t))
(define (failure-retry! r f)
  (check-program 'failure-retry!)
  (when (and (failure-retryable? f) (take! r f))
    (define i (failure-invocation f))
    (define el (invocation-element i))
    (define again (failure-again f))
    (if (eq? again 'element)
        (invalidate! el '(measure paint accessibility))
        (invoke-callback #:kind (invocation-kind i) #:name (invocation-name i) #:element el #:owner (failure-owner f) call-retryable again)))
  (void))
(define (failure-skip! r f)
  (check-program 'failure-skip!)
  (define i (failure-invocation f))
  (when (and (take! r f) (hook? i))
    (hash-update! (failure-log-skipped r) (invocation-element i) (lambda (names) (cons (invocation-name i) names)) '()))
  (void))
