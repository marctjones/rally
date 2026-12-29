#lang racket/base
;; What failed in a program's code, and what a person can choose then (tree/failures.rkt and rally-kit/failure-bar.rkt, rally #656).
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/list
         "../rally/main.rkt" "../rally/test.rkt" "../rally/element.rkt" "../rally/owners.rkt" "../rally-kit/failure-bar.rkt")

(define (settle hl) (for ([_ 3]) (run-host-step!) (headless-frame! hl)))
(define (failures r) (signal-peek (failure-log-failures r)))
(define (message f) (exn-message (failure-raised f)))
(define-syntax-rule (recovering r body ...)
  (let ([r (make-failure-log #:otherwise (lambda (thunk default _i) (with-handlers ([void (lambda (_) default)]) (thunk))))])
    (parameterize ([current-invoker (failure-log-invoker r)]) body ...)))

(test-case "a callback that raises is kept, and only what says so can be run again"
  (recovering r
    (define tries 0)
    (define el (column (button "Plain" #:action (lambda () (error "plain")))
                       (button "Safe" #:action (lambda () (set! tries (add1 tries)) (call-retryable (lambda () (when (< tries 3) (set! tries (add1 tries)) (error "busy"))))))))
    (define hl (make-headless el))
    (click! (find hl #:name "Plain")) (click! (find hl #:name "Safe")) (settle hl)
    (check-equal? (map message (failures r)) '("plain" "busy"))
    (check-equal? (map failure-retryable? (failures r)) '(#f #t))
    (check-equal? tries 2)
    ;; from where call-retryable began, and not the whole action
    (failure-retry! r (second (failures r))) (settle hl)
    (check-equal? tries 3)
    (check-equal? (length (failures r)) 2 "it failed again, and comes back")
    (failure-retry! r (second (failures r))) (settle hl)
    (check-equal? tries 3)
    (check-equal? (map message (failures r)) '("plain"))
    (failure-retry! r (first (failures r)))
    (check-equal? (length (failures r)) 1 "what may not run again stays")
    (failure-skip! r (first (failures r)))
    (check-equal? (failures r) '())))

(test-case "what a call around this one may run again is not this one's"
  (recovering r
    (define s (signal 0))
    (signal-observe! s (lambda (_) (error "observer")))
    (define hl (make-headless (button "Go" #:action (lambda () (call-retryable (lambda () (signal-update! s add1)))))))
    (click! (find hl #:name "Go")) (settle hl)
    (check-equal? (map failure-retryable? (failures r)) '(#f))))

(define works? #f)
(define-element faulty #:layout (lambda (el c) (size 40 20)) #:paint (lambda (el g w h) (unless works? (error "cannot draw"))))
(test-case "a drawing that fails in each frame is one failure, whose retry draws again, and which is not offered again once skipped"
  (recovering r
    (define o (make-owner "Charts"))
    (define drawing #f)
    (define el (column (owned-view o (lambda () (set! drawing (faulty)) drawing)) (button "Go")))
    (define hl (make-headless el))
    (define (again!) (invalidate! drawing '(paint)) (settle hl))
    (again!) (again!)
    (check-equal? (length (failures r)) 1)
    (define f (first (failures r)))
    (check-equal? (owner-name (invocation-owner (failure-invocation f))) "Charts")
    (check-true (failure-retryable? f))
    (failure-retry! r f) (settle hl)
    (check-equal? (length (failures r)) 1 "it still cannot")
    (set! works? #t)
    (failure-retry! r (first (failures r))) (settle hl) (again!)
    (check-equal? (failures r) '())
    (set! works? #f)
    (again!)
    (failure-skip! r (first (failures r))) (again!)
    (check-equal? (failures r) '())))

(test-case "nothing of a closed owner's runs again"
  (recovering r
    (define ran 0)
    (define o (make-owner "Notes"))
    (invoke-callback #:owner o (lambda () (call-retryable (lambda () (set! ran (add1 ran)) (error "no")))))
    (settle (make-headless (column)))
    (define f (first (failures r)))
    (close-owner! o)
    (check-false (failure-retryable? f))
    (failure-retry! r f)
    (check-equal? ran 1)))

(test-case "the bar names whose code it was, offers what can be done, and leaves when that is done"
  (recovering r
    (define inside '())
    (define works? #f)
    (define o (make-owner "Rates"))
    (define hl (make-headless (column (failure-bar r #:look-inside (lambda (f) (set! inside (cons f inside))))
                                      (owned-view o (lambda () (button "Fetch" #:action (lambda () (call-retryable (lambda () (unless works? (error "no answer")))))))))
                              #:width 700 #:height 300))
    (define (buttons) (filter (lambda (n) (pair? (find-all hl #:role 'button #:name n))) '("Try Again" "Skip" "Look Inside")))
    (check-equal? (buttons) '())
    (click! (find hl #:name "Fetch")) (settle hl)
    (check-equal? (buttons) '("Try Again" "Skip" "Look Inside"))
    (check-not-false (find hl #:name #rx"Rates.*no answer"))
    (click! (find hl #:name "Look Inside"))
    (check-equal? (length inside) 1)
    (set! works? #t)
    (click! (find hl #:name "Try Again")) (settle hl)
    (check-equal? (buttons) '())))
