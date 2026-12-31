#lang racket/base
;; No observer hears half of an update (rally #775; docs/DESIGN.md section 5): every call through the invoker is a transaction, and so is every event
;; of a host's loop. Each case here heard a state in between on 0.81.
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/logging
         "../rally/private/tree/signal.rkt" "../rally/private/tree/invoker.rkt" "../rally/private/tree/batch.rkt"
         "../rally/private/controls/simple.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/theme/default.rkt"
         "../rally/private/host/headless.rkt" "../rally/private/entry/test-kit.rkt")

;; Two signals that a computed one reads, and what an observer of that one hears
(define (pair-heard)
  (define b (signal 0)) (define c (signal 0))
  (define heard '())
  (define both (computed (lambda () (list (signal-ref b) (signal-ref c)))))
  (signal-observe! both (lambda (v) (set! heard (cons v heard))))
  (values b c (lambda () (reverse heard))))
(define-syntax-rule (quietly body ...)
  (with-intercepted-logging void (lambda () body ...) #:logger (current-logger) 'error 'rally))

(test-case "an observer that sets two signals: who observes both hears them once, together"
  (define a (signal 0))
  (define-values (b c heard) (pair-heard))
  (signal-observe! a (lambda (v) (signal-set! b v) (signal-set! c v)))
  (signal-set! a 1)
  (check-equal? (heard) '((1 1)))
  (signal-set! a 2)
  (check-equal? (heard) '((1 1) (2 2))))

(test-case "a callback that sets two signals is one update, and a call inside a call tells when it returns"
  (define-values (b c heard) (pair-heard))
  (invoke-callback (lambda () (signal-set! b 5) (signal-set! c 5)))
  (check-equal? (heard) '((5 5)))
  ;; the code that made the inner call goes on with what it changed: a control that reports a choice, and then goes by its bound value
  (define inside #f)
  (invoke-callback (lambda ()
                     (signal-set! b 6) (signal-set! c 6)
                     (invoke-callback (lambda () (signal-set! b 7) (signal-set! c 7) (set! inside (heard))))
                     (set! inside (list inside (heard)))
                     (signal-set! b 8) (signal-set! c 8)))
  (check-equal? inside '(((5 5)) ((5 5) (7 7))))
  (check-equal? (heard) '((5 5) (7 7) (8 8))))

(test-case "a button's action that sets two signals, pressed as a person presses it"
  (define-values (b c heard) (pair-heard))
  (define hl (make-headless (column (button "Both" #:action (lambda () (signal-set! b 5) (signal-set! c 5)))) #:width 200 #:height 100 #:theme light-theme))
  (headless-frame! hl)
  (click! (find hl #:role 'button #:name "Both"))
  (check-equal? (heard) '((5 5))))

(test-case "what a thread posts to two signals in one turn is one update"
  (define-values (b c heard) (pair-heard))
  (define hl (make-headless (column (text "x")) #:width 200 #:height 100 #:theme light-theme))
  (headless-frame! hl)
  (thread-wait (thread (lambda () (signal-post! b 7) (signal-post! c 7))))
  (headless-frame! hl)
  (check-equal? (heard) '((7 7))))

(test-case "an observer that raises still lets the others hear, and what it set before is told"
  (define a (signal 0))
  (define-values (b c heard) (pair-heard))
  (define also '())
  (signal-observe! a (lambda (v) (signal-set! b v) (error "the first observer fails")))
  (signal-observe! a (lambda (v) (set! also (cons v also))))
  (quietly (signal-set! a 1))
  (check-equal? also '(1))
  (check-equal? (heard) '((1 0))))

(test-case "a callback that raises after its first change still has that change told, once, whatever the invoker does with the raise"
  (for ([invoker (list guarded-invoker direct-invoker)])
    (define-values (b c heard) (pair-heard))
    (parameterize ([current-invoker invoker])
      (quietly (with-handlers ([exn:fail? void])
                 (invoke-callback (lambda () (signal-set! b 1) (signal-set! b 2) (error "half way") (signal-set! c 2))))))
    (check-equal? (heard) '((2 0)))
    (signal-set! c 9)
    (check-equal? (heard) '((2 0) (2 9)) "and nothing is held back after it")))

(test-case "a callback that is left by a jump has its changes told, and the next change is told at once"
  (define-values (b c heard) (pair-heard))
  (let/ec leave (parameterize ([current-invoker direct-invoker]) (invoke-callback (lambda () (signal-set! b 1) (signal-set! c 1) (leave)))))
  (check-equal? (heard) '((1 1)))
  (signal-set! b 2)
  (check-equal? (heard) '((1 1) (2 1))))

(test-case "a callback reads the signal that it set, and what an observer keeps up to date only after it returns"
  (define s (signal 0))
  (define copy 0)
  (signal-observe! s (lambda (v) (set! copy v)))
  (define seen #f)
  (invoke-callback (lambda () (signal-set! s 1) (set! seen (list (signal-ref s) copy))))
  (check-equal? seen '(1 0))
  (check-equal? copy 1))

(test-case "with-transaction nests in a call and outside of one, and what was started in it for later is in none"
  (define-values (b c heard) (pair-heard))
  (with-transaction (signal-set! b 1) (with-transaction (signal-set! c 1)) (check-equal? (heard) '()))
  (check-equal? (heard) '((1 1)))
  (define later #f)
  (invoke-callback (lambda () (signal-set! b 2) (set! later (let ([p (current-parameterization)]) (lambda () (call-with-parameterization p (lambda () (signal-set! c 2))))))))
  (check-equal? (heard) '((1 1) (2 1)))
  (later)
  (check-equal? (heard) '((1 1) (2 1) (2 2)) "told at once: the call is over")
  (check-false (pending-changes)))

(test-case "a turn inside a transaction is no part of it: what was changed before is told first, and the turn's changes at once"
  (define-values (b c heard) (pair-heard))
  (define during #f)
  (invoke-callback
   (lambda ()
     (signal-set! b 1)
     (call-in-turn #f (lambda ()
                        (set! during (heard))
                        (invoke-callback (lambda () (signal-set! b 2) (signal-set! c 2)))
                        (set! during (list during (heard)))))
     (signal-set! b 3) (signal-set! c 3)
     (check-equal? (heard) '((1 0) (2 2)) "the call goes on as a transaction")))
  (check-equal? during '(((1 0)) ((1 0) (2 2))))
  (check-equal? (heard) '((1 0) (2 2) (3 3))))
