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
;; Racket CS runs a callback in atomic mode, which is a count of how often it was entered: this leaves
;; it, sleeps, and enters it again as often. Native frames must be left in the order they were entered,
;; so only one thread may ever wait on top of some, and it is the pump's: the others' foreign calls,
;; made during a turn, are over before the pump goes on, because each callback of theirs is atomic. An OS
;; loop that one of those calls starts gets no turns, since turns are shut while one is being given.
(require racket/contract/base ffi/unsafe/atomic)
(provide (contract-out
          [call-dispatching (-> (-> any) any)]
          [turns-open? (-> boolean?)]
          [give-turns (->* () (#:until (-> any/c) #:most (>=/c 0)) void?)]))

;; A turn ends when the other threads all wait again. (sleep 0) would not do: with no thread ready to run it comes
;; straight back, and the scheduler looks at whose sleep is over only as Racket code runs, which none does while the
;; OS waits. So timers and sleeping threads stood still. A thread that never waits gets longest-turn.
(define longest-turn 0.004)   ; seconds

(define open? #f)
(define (turns-open?) open?)

(define (call-dispatching thunk)
  (when open? (error 'call-dispatching "the OS is dispatching already"))
  (dynamic-wind (lambda () (start-atomic) (set! open? #t))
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
         (sync/timeout longest-turn (system-idle-evt))
         (unless (or (done?) (>= (current-inexact-monotonic-milliseconds) limit)) (loop))))
     (lambda ()
       (for ([_ (in-range depth)]) (start-atomic))
       (set! open? #t)))))

(module+ test
  (require rackunit ffi/unsafe "callback.rkt")
  ;; qsort stands for an OS call that loops and calls back
  (define _compare (_fun #:atomic? #t _pointer _pointer -> _int))
  (define qsort (get-ffi-obj 'qsort #f (_fun _pointer _size _size _fpointer -> _void)
                             (lambda () (get-ffi-obj 'qsort (ffi-lib "msvcrt") (_fun _pointer _size _size _fpointer -> _void)))))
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
    (check-true (<= 20 (- (current-inexact-monotonic-milliseconds) t0) 1000)))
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
  (test-case "a raise inside shuts it again"
    (check-exn exn:fail? (lambda () (call-dispatching (lambda () (error "boom")))))
    (check-false (turns-open?)) (check-false (in-atomic-mode?)))
  (test-case "a thread that sleeps, and one that waits with a timeout, go on while the OS waits"
    (define os-wait
      (if (eq? (system-type 'os) 'windows)
          (get-ffi-obj 'Sleep (ffi-lib "kernel32") (_fun _uint32 -> _void))
          (let ([usleep (get-ffi-obj 'usleep #f (_fun _uint32 -> _int))]) (lambda (ms) (usleep (* 1000 ms))))))
    (define-values (slept waited) (values 0 0))
    (define c (make-custodian))
    (parameterize ([current-custodian c])
      (thread (lambda () (let loop () (sleep 0.01) (set! slept (add1 slept)) (loop))))
      (thread (lambda () (let loop () (sync/timeout 0.02 never-evt) (set! waited (add1 waited)) (loop)))))
    (call-dispatching (lambda () (for ([_ (in-range 60)]) (os-wait 8) (give-turns))))
    (custodian-shutdown-all c)
    (check-true (> slept 15) (format "~a sleeps of 10 ms in half a second" slept))
    (check-true (> waited 8) (format "~a waits of 20 ms in half a second" waited))))
