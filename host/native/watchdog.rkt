#lang racket/base
;; A watchdog for a stuck interface thread (layer 3; rally #368). The loop's thread says when a turn's work begins and
;; ends. When one has lasted longer than the limit, the log gets an error (topic rally), which Racket prints unless told
;; otherwise, that says for how long and where that thread is, once for each such stretch of work.
;;
;;   (current-watchdog-limit)   milliseconds, or #f for no watchdog. At first 2000 where the program runs from its
;;       source or compiled files, and #f in an executable that raco exe made: a shipped program chooses. The loop's
;;       thread reads it at each turn
;;   (make-watchdog)            one for each loop. Its thread starts with the first turn that has a limit
;;   (watchdog-work! d) (watchdog-rest! d)    the calling thread begins a stretch of work, or waits for events from now on
;;
;; Its clock is Racket's; the submodule `clock` lets a test give one that stands still until it is told to go on.
;;
;; It sees what Racket's scheduler can see. A foreign call that does not return stops this thread too, and is not reported.
(require racket/contract/base racket/string (only-in racket/list partition) "../../private/interface-thread.rkt")
(provide (contract-out
          [current-watchdog-limit (parameter/c (or/c #f (and/c real? positive?)))]
          [make-watchdog (-> watchdog?)]
          [watchdog? (-> any/c boolean?)]
          [watchdog-work! (-> watchdog? void?)]
          [watchdog-rest! (-> watchdog? void?)]))

(define-logger rally)

;; raco exe names an embedded module with a symbol; a module that came from a file has a path
(define from-files? (path? (variable-reference->module-source (#%variable-reference))))
(define current-watchdog-limit (make-parameter (and from-files? 2000) #f 'current-watchdog-limit))

;; A stretch of work: the thread at it, when it began and how long it may last. work: the stretch now, or #f. wake: posted when
;; one begins and the watching thread sleeps, so that an idle program has no thread that wakes.
(struct stretch (thread began limit))
(struct watchdog ([work #:mutable] [watcher #:mutable] [asleep? #:mutable] wake clock))
(define (make-watchdog) (watchdog #f #f #t (make-semaphore 0) (current-watchdog-clock)))

;; now: a thunk for the milliseconds since some moment. alarm: given milliseconds, an event that is ready once they are over.
(struct clock (now alarm))
(define (monotonic) (current-inexact-monotonic-milliseconds))
(define current-watchdog-clock   ; read by make-watchdog
  (make-parameter (clock monotonic (lambda (ms) (alarm-evt (+ (monotonic) ms) #t))) #f 'current-watchdog-clock))
(define (now d) ((clock-now (watchdog-clock d))))

(define (watchdog-work! d)
  (define limit (current-watchdog-limit))
  (set-watchdog-work! d (and limit (stretch (current-thread) (now d) limit)))
  (when limit
    (unless (watchdog-watcher d)
      ;; of no program's custodian: it outlives whoever opened the first window
      (set-watchdog-watcher! d (parameterize ([current-custodian host-custodian]) (thread (lambda () (watch d))))))
    (when (watchdog-asleep? d)
      (set-watchdog-asleep?! d #f)
      (semaphore-post (watchdog-wake d)))))

(define (watchdog-rest! d) (set-watchdog-work! d #f))

;; Looks when the stretch it saw would be over its limit; goes to sleep when no work is under way then.
(define (watch d)
  (let loop ([reported #f])
    (define s (watchdog-work d))
    (cond
      [(or (not s) (eq? s reported) (thread-dead? (stretch-thread s)))
       (set-watchdog-asleep?! d #t)
       ;; a stretch that began between the look and the line above posted nothing
       (when (eq? (watchdog-work d) s) (semaphore-wait (watchdog-wake d)))
       (loop reported)]
      [else
       (define left (- (+ (stretch-began s) (stretch-limit s)) (now d)))
       (cond [(positive? left) (sync ((clock-alarm (watchdog-clock d)) left)) (loop reported)]
             [else (report d s) (loop s)])])))

(define (report d s)
  (log-rally-error "the interface thread has not taken a turn for ~a ms; it is at:~a"
                   (inexact->exact (round (- (now d) (stretch-began s))))
                   (where-is (stretch-thread s))))

;; The innermost calls that thread is in, one a line, as an error message shows them.
(define (where-is t)
  (string-append*
   (for/list ([c (in-list (continuation-mark-set->context (continuation-marks t)))] [_ (in-range 16)])
     (define at (cdr c))
     (format "\n   ~a~a" (or (car c) "...")
             (if at (format " ~a:~a:~a" (srcloc-source at) (srcloc-line at) (srcloc-column at)) "")))))

(module+ clock
  (provide current-watchdog-clock make-test-clock)
  ;; A clock for tests, and (advance! ms), which moves it on and returns when the threads that this woke have done what
  ;; they had to: all of them wait again, so what a watchdog reports has been logged.
  (define (make-test-clock)
    (define time 0)
    (define alarms '())   ; (due . semaphore)
    (define (settle) (sync (system-idle-evt)))
    (define (advance! ms)
      (settle)
      (set! time (+ time ms))
      (define-values (due later) (partition (lambda (a) (<= (car a) time)) alarms))
      (set! alarms later)
      (for ([a (in-list due)]) (semaphore-post (cdr a)))
      (settle)
      (void))
    (define (alarm ms)
      (define s (make-semaphore 0))
      (set! alarms (cons (cons (+ time ms) s) alarms))
      s)
    (values (clock (lambda () time) alarm) advance!)))

(module+ test
  (require rackunit (submod ".." clock))
  (define-syntax-rule (with-limit ms body ...) (parameterize ([current-watchdog-limit ms]) body ...))
  ;; a watchdog with a clock of its own; advance! moves that on
  (define (dog-and-clock)
    (define-values (c advance!) (make-test-clock))
    (values (parameterize ([current-watchdog-clock c]) (make-watchdog)) advance!))
  ;; the errors logged while body runs
  (define (reports body)
    (define r (make-log-receiver (current-logger) 'error 'rally))
    (body)
    (let loop ([seen '()])
      (define v (sync/timeout 0 r))
      (if v (loop (cons (vector-ref v 1) seen)) (reverse seen))))

  (test-case "work over the limit is reported once, with where the thread is"
    (define-values (d advance!) (dog-and-clock))
    (define seen (reports (lambda () (with-limit 30 (watchdog-work! d) (advance! 200) (advance! 200) (watchdog-rest! d)))))
    (check-equal? (length seen) 1)
    (check-regexp-match #rx"has not taken a turn for 200 ms" (car seen))
    (check-regexp-match #rx"watchdog.rkt" (car seen)))
  (test-case "it is reported when the limit is over, and not before"
    (define-values (d advance!) (dog-and-clock))
    (with-limit 30
      (check-equal? (length (reports (lambda () (watchdog-work! d) (advance! 29)))) 0)
      (check-equal? (length (reports (lambda () (advance! 1)))) 1)
      (watchdog-rest! d)))
  (test-case "each stretch is reported, and one after a rest too"
    (define-values (d advance!) (dog-and-clock))
    (define seen (reports (lambda () (with-limit 20 (for ([_ 3]) (watchdog-work! d) (advance! 100) (watchdog-rest! d) (advance! 30))))))
    (check-equal? (length seen) 3))
  (test-case "short work, waiting, and a limit of #f are not reported"
    (define-values (d advance!) (dog-and-clock))
    (check-equal? (reports (lambda () (with-limit 500 (for ([_ 20]) (watchdog-work! d) (advance! 100) (watchdog-rest! d)) (advance! 1000)))) '())
    (check-equal? (reports (lambda () (with-limit #f (watchdog-work! d) (advance! 1000) (watchdog-rest! d)))) '()))
  (test-case "a thread that was killed at work is not stuck"
    (define-values (d advance!) (dog-and-clock))
    (define t (thread (lambda () (with-limit 20 (watchdog-work! d) (sync never-evt)))))
    (advance! 0) (kill-thread t)
    (check-equal? (reports (lambda () (advance! 50))) '()))
  (test-case "the clock that a program has goes by itself"
    (define d (make-watchdog))
    (define r (make-log-receiver (current-logger) 'error 'rally))
    (with-limit 20 (watchdog-work! d))
    (check-not-false (sync/timeout 30 r))
    (watchdog-rest! d)))
