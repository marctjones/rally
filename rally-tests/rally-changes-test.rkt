#lang racket/base
;; The record of what a program did (tree/changes.rkt, rally #643): its steps, going back and forward through them, and what it cannot bring back.
(require rackunit racket/list "../rally/private/tree/changes.rkt" "../rally/private/tree/signal.rkt" "../rally/private/tree/invoker.rkt" "../rally/private/tree/element.rkt"
         "../rally/private/elements/text.rkt" (only-in "../rally/private/base/interface-thread.rkt" claim-interface-thread!))
(void (claim-interface-thread!))
(define-syntax-rule (recorded options body ...)
  (dynamic-wind (lambda () (record-changes! #f) (record-changes! #t . options)) (lambda () body ...) (lambda () (record-changes! #f))))
(define (changes-of s) (for/list ([c (in-list (step-changes s))]) (list (object-name (change-signal c)) (change-old c) (change-new c))))
(define (back!) (show-step! (step-before)))
(define (forward!) (show-step! (step-after)))

(test-case "a call is one step with all it changed, also what observers did; so are a transaction and a change outside of any call"
  (recorded ()
    (define a (signal 1 #:name 'a)) (define b (signal 0 #:name 'b))
    (signal-observe! a (lambda (v) (signal-set! b (* 10 v))))
    (invoke-callback #:name 'on-click (lambda () (signal-set! a 2) (signal-set! a 3)))
    (with-transaction (signal-set! a 4) (signal-set! b 7))
    (signal-set! b 8)
    (signal-set! b 8)
    (check-equal? (map changes-of (change-steps)) '(((a 1 3) (b 0 30)) ((a 3 4) (b 30 40)) ((b 40 8))))
    (check-equal? (map step-cause (change-steps)) '("on-click" #f #f))))

(test-case "back and forward, and a change after going back goes on from there; what was gone back over can still be returned to"
  (recorded ()
    (define a (signal 1)) (define b (signal 'x))
    (signal-set! a 2) (signal-set! b 'y) (signal-set! a 3)
    (define (now) (list (signal-peek a) (signal-peek b)))
    (check-false (step-after))
    (back!) (check-equal? (now) '(2 y))
    (back!) (check-equal? (now) '(2 x))
    (back!) (check-equal? (now) '(1 x))
    (check-false (step-before))
    (check-equal? (length (change-steps)) 4 "several goings in a row are one step")
    (forward!) (check-equal? (now) '(2 x))
    (signal-set! a 50)
    (check-false (step-after))
    (back!) (check-equal? (now) '(2 x) "back to where that change began")
    (forward!) (check-equal? (now) '(50 x) "the newest way from here")
    (check-true (show-step! (step-id (third (change-steps)))))
    (check-equal? (now) '(3 y))
    (check-false (show-step! 1000000))))

(test-case "a signal that an observer sets while the state goes back has the recorded value in the end"
  (recorded ()
    (define a (signal 1)) (define log (signal '()))
    (signal-observe! a (lambda (v) (signal-update! log (lambda (l) (cons v l)))))
    (signal-set! a 2) (signal-set! a 3)
    (back!)
    (check-equal? (list (signal-peek a) (signal-peek log)) '(2 (2)))))

(test-case "only so many steps are kept, and none after the record has ended"
  (define a (signal 0))
  (recorded (#:most 3)
    (for ([n (in-range 1 11)]) (signal-set! a n))
    (check-equal? (map changes-of (change-steps)) '(((#f 7 8)) ((#f 8 9)) ((#f 9 10))))
    (for ([_ 3]) (back!))
    (check-equal? (signal-peek a) 7) (check-false (step-before)))
  (signal-set! a 11)
  (check-equal? (change-steps) '()))

(test-case "what a tool changes for itself is not recorded"
  (recorded ()
    (define a (signal 0))
    (unrecorded (signal-set! a 1))
    (check-equal? (change-steps) '())))

(test-case "the elements that followed, which the record does not hold"
  (recorded ()
    (define words (signal "one"))
    (define t (text words))
    (check-equal? (change-steps) '() "a change that no signal made is no step")
    (signal-set! words "two")
    (check-equal? (length (change-steps)) 1)))

(test-case "what can be changed in place, and what cannot be told"
  (struct closed (x)) (struct open (x) #:transparent) (struct changeable ([x #:mutable]) #:transparent)
  (check-equal? (map can-change-inside? (list 1 '(1 "a" b) (vector-immutable 1 2) (hash 'a '(1)) (open 1) void)) '(#f #f #f #f #f #f))
  (check-equal? (map can-change-inside? (list (vector 1) (list 1 (box 2)) (make-hash) (hash 'a (vector 1)) (open (vector 1)) (changeable 1))) '(#t #t #t #t #t #t))
  (check-equal? (can-change-inside? (closed 1)) 'unknown)
  (define loop (make-vector 1 #f)) (vector-set! loop 0 loop)
  (check-equal? (can-change-inside? loop) #t))
