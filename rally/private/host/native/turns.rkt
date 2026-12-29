#lang racket/base
;; Turns for Racket's threads while the OS runs a loop of its own (layer 3; docs/DESIGN.md §9, rally
;; #155 and #104). Dragging a window's edge, or opening a native menu, makes AppKit or Windows loop
;; inside the very call that dispatched the mouse press, and every Racket thread shares the OS thread
;; that call is on. So the backend asks the OS to call back now and then, and the callback gives turns.
;;
;;   (call-dispatching thunk)   thunk dispatches one OS event, in atomic mode. Only a backend's pump
;;       thread calls it, and thunk runs no Rally code but the callbacks the OS makes
;;   (give-turns #:until done? #:most ms)   from a callback the OS made under call-dispatching, on the
;;       same thread: every other Racket thread that can run gets a turn, outside atomic mode, then
;;       again until (done?) or until ms have gone by. Anywhere else it does nothing
;;   (turns-open?)              whether give-turns would do anything here
;;
;; RALLY_NO_TURNS=1 is the fallback for a Racket or an OS on which this does not hold: turns never open, so nothing below
;; depends on what Racket does not promise. The window's timers and threads then stand still while the OS loops, and go on after it.
;;
;; Racket CS runs a callback in atomic mode, which is a count of how often it was entered: this leaves
;; it, sleeps a moment, and enters it again as often. Racket's documentation does not promise that this
;; works in a callback: rally-tests/rally-turns-test.rkt checks it on every OS. Native frames must be left in the order they were entered,
;; so only one thread may ever wait on top of some, and it is the pump's: the others' foreign calls,
;; made during a turn, are over before the pump goes on, because each callback of theirs is atomic. An OS
;; loop that one of those calls starts gets no turns, since turns are shut while one is being given.
(require "../../../platform/private/system-library.rkt" racket/contract/base ffi/unsafe/atomic)
(provide (contract-out
          [call-dispatching (-> (-> any) any)]
          [turns-open? (-> boolean?)]
          [give-turns (->* () (#:until (-> any/c) #:most (>=/c 0)) void?)]))

(define open? #f)
(define (turns-open?) open?)
(define (turns-allowed?) (not (equal? (getenv "RALLY_NO_TURNS") "1")))

(define (call-dispatching thunk)
  (when open? (error 'call-dispatching "the OS is dispatching already"))
  (dynamic-wind (lambda () (start-atomic) (set! open? (turns-allowed?)))
                thunk
                (lambda () (set! open? #f) (end-atomic))))

(define (give-turns #:until [done? (lambda () #t)] #:most [ms 0])
  (when open?
    (define limit (+ (current-inexact-monotonic-milliseconds) ms))
    (define depth 0)
    (dynamic-wind
     (lambda ()
       (set! open? #f)
       (let leave () (when (in-atomic-mode?) (set! depth (add1 depth)) (end-atomic) (leave))))
     (lambda ()
       (let loop ()
         ;; not (sleep 0): with no other thread ready that returns at once, before Racket looks whether a
         ;; sleeping thread is due, so an idle program's timers would stand still
         (sleep 0.0001)
         (unless (or (done?) (>= (current-inexact-monotonic-milliseconds) limit)) (loop))))
     (lambda ()
       (for ([_ (in-range depth)]) (start-atomic))
       (set! open? #t)))))

(module+ test
  (require rackunit ffi/unsafe "callback.rkt")
  ;; qsort stands for an OS call that loops and calls back
  (define _compare (_fun #:atomic? #t _pointer _pointer -> _int))
  (define qsort (get-ffi-obj 'qsort #f (_fun _pointer _size _size _fpointer -> _void)
                             (lambda () (get-ffi-obj 'qsort (system-library "msvcrt") (_fun _pointer _size _size _fpointer -> _void)))))
  (define (sorted l each)
    (define n (length l))
    (define p (malloc 'raw (* 4 n)))
    (for ([v (in-list l)] [i (in-naturals)]) (ptr-set! p _int32 i v))
    (define compare (foreign-callback (lambda (a b) (each) (- (ptr-ref a _int32) (ptr-ref b _int32))) (callback-type _compare 0)))
    (qsort p n 4 compare)
    (begin0 (for/list ([i (in-range n)]) (ptr-ref p _int32 i)) (free p)))
  (define numbers '(5 3 9 1 7 2 8 6 4 0))
  (define in-order '(0 1 2 3 4 5 6 7 8 9))

  (test-case "other threads run, outside atomic mode, while an OS call is still on the stack"
    (define ran 0) (define atomic? 'unseen)
    (define t (thread (lambda () (let loop () (set! atomic? (in-atomic-mode?)) (set! ran (add1 ran)) (sleep 0) (loop)))))
    (define seen '())
    (check-equal? (call-dispatching (lambda () (sorted numbers (lambda () (give-turns) (set! seen (cons ran seen)))))) in-order)
    (kill-thread t)
    (check-true (> (car seen) 5)) (check-false atomic?)
    (check-false (in-atomic-mode?)) (check-false (turns-open?)))
  (test-case "threads that collect, raise and make such calls themselves leave the stack in order"
    (define done 0)
    (define ts (for/list ([f (list (lambda () (collect-garbage 'minor)) (lambda () (with-handlers ([void void]) (raise 'x)))
                                   (lambda () (unless (equal? (sorted numbers give-turns) in-order) (error "unsorted"))))])
                 (thread (lambda () (let loop () (f) (set! done (add1 done)) (sleep 0) (loop))))))
    (for ([_ 30]) (check-equal? (call-dispatching (lambda () (sorted numbers give-turns))) in-order))
    (for-each kill-thread ts)
    (check-true (> done 30)))
  (test-case "#:until waits for another thread's work, and #:most bounds the wait"
    (define n 0)
    (define t (thread (lambda () (let loop () (sleep 0.002) (set! n (add1 n)) (loop)))))
    (call-dispatching (lambda () (sorted '(2 1) (lambda () (give-turns #:until (lambda () (>= n 5)) #:most 5000)))))
    (check-true (>= n 5))
    (kill-thread t)
    (define t0 (current-inexact-monotonic-milliseconds))
    (call-dispatching (lambda () (sorted '(2 1) (lambda () (give-turns #:until (lambda () #f) #:most 20)))))
    (check-true (<= 20 (- (current-inexact-monotonic-milliseconds) t0) 30000)))
  (test-case "no turns are given in a callback of an ordinary call, or of one made during a turn"
    (define ran 0)
    (define t (thread (lambda () (let loop () (set! ran (add1 ran)) (sleep 0) (loop)))))
    (sleep 0)
    (define before ran)
    (sorted numbers give-turns)
    (check-equal? ran before)
    (kill-thread t)
    (define inner 'unseen)
    (define t2 (thread (lambda () (sorted '(2 1) (lambda () (set! inner (turns-open?)))))))
    (call-dispatching (lambda () (sorted numbers give-turns)))
    (thread-wait t2)
    (check-false inner))
  (test-case "RALLY_NO_TURNS=1: no other thread runs until the OS call is over, and all of it is in atomic mode"
    (define-values (ran during atomic?) (values 0 '() #t))
    (define t (thread (lambda () (let loop () (set! ran (add1 ran)) (sleep 0) (loop)))))
    (sleep 0)
    (define env (environment-variables-copy (current-environment-variables)))
    (environment-variables-set! env #"RALLY_NO_TURNS" #"1")
    (parameterize ([current-environment-variables env])
      (check-equal? (call-dispatching
                     (lambda ()
                       (set! ran 0)
                       (sorted numbers (lambda ()
                                         (give-turns #:until (lambda () #f) #:most 5000)
                                         (set! atomic? (and atomic? (in-atomic-mode?)))
                                         (set! during (cons ran during))))))
                    in-order))
    (check-true (and (pair? during) (andmap zero? during)))
    (check-true atomic?)
    (check-false (in-atomic-mode?))
    (sleep 0.01)
    (check-true (> ran 0) "it goes on afterwards")
    (kill-thread t))
  (test-case "a raise inside shuts it again"
    (check-exn exn:fail? (lambda () (call-dispatching (lambda () (error "boom")))))
    (check-false (turns-open?)) (check-false (in-atomic-mode?))))
