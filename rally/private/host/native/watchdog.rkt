#lang racket/base
;; A watchdog for a stuck interface thread (layer 3; rally #368, #412). The loop's thread says when a turn's work begins and
;; ends. When one has lasted longer than the limit, or one call of an owner's code longer than that owner's limit
;; (tree/owner.rkt), a procedure of the program's is told, which may end the call that is at work.
;;
;;   (current-watchdog-limit)   milliseconds, or #f for no watchdog. At first 2000 where the program runs from its
;;       source or compiled files, and #f in an executable that raco exe made: a shipped program chooses. The loop's
;;       thread reads it at each turn
;;   (current-watchdog-action)  what is called, on the watchdog's thread, with a stall: once for each stretch of work that is over
;;       the limit, and again when a call was ended and the work goes on past another; and for each owner's call over its owner's.
;;       At first report-stall: the log gets an error (topic rally), which Racket prints unless told otherwise, that says for how
;;       long and where the thread is; and a call that is over its owner's limit is ended. Read as the limit is
;;   stall-ms, stall-thread     how long the work, or the call, has taken, and the interface thread
;;   stall-invocation           what the invoker was told of the call (tree/invoker.rkt), or #f where no call of the program's is at work
;;   stall-overdue?             whether it is the owner's limit that is over
;;   (end-stalled-call! s)      breaks that call: -> whether there was one, and it was not over. Rally's own work is never broken off, so
;;                              what comes of it is what comes of a call that raises (tree/invoker.rkt)
;;   (make-watchdog)            one for each loop. Its thread starts with the first turn that has a limit
;;   (watchdog-work! d) (watchdog-rest! d)    the calling thread begins a stretch of work, or waits for events from now on
;;
;; Its clock is Racket's; the submodule `clock` lets a test give one that stands still until it is told to go on.
;;
;; An owner's call is looked at as often as the shortest limit there is, so one is told of at the latest after twice its limit.
;; It sees what Racket's scheduler can see. A foreign call that does not return stops this thread too, and is not reported.
(require racket/contract/base racket/string (only-in racket/list partition) "../../base/interface-thread.rkt" "../../tree/owner.rkt" "../../tree/invoker.rkt")
(provide (contract-out
          [current-watchdog-limit (parameter/c (or/c #f (and/c real? positive?)))]
          [current-watchdog-action (parameter/c (-> stall? any))]
          [report-stall (-> stall? void?)]
          [stall? (-> any/c boolean?)]
          [stall-ms (-> stall? real?)]
          [stall-thread (-> stall? thread?)]
          [stall-invocation (-> stall? (or/c #f invocation?))]
          [stall-overdue? (-> stall? boolean?)]
          [end-stalled-call! (-> stall? boolean?)]
          [make-watchdog (-> watchdog?)]
          [watchdog? (-> any/c boolean?)]
          [watchdog-work! (-> watchdog? void?)]
          [watchdog-rest! (-> watchdog? void?)]))

(define-logger rally)

;; raco exe names an embedded module with a symbol; a module that came from a file has a path
(define from-files? (path? (variable-reference->module-source (#%variable-reference))))
(define ((program-only who) v) (check-program who) v)   ; no owner's code sets it (tree/owner.rkt)
(define current-watchdog-limit (make-parameter (and from-files? 2000) (program-only 'current-watchdog-limit) 'current-watchdog-limit))

;; call: the one at work, or #f
(struct stall (thread ms call overdue? [ended? #:mutable]))
(define (stall-invocation s) (let ([c (stall-call s)]) (and c (call-invocation c))))
(define (end-stalled-call! s)
  (define ended? (let ([c (stall-call s)]) (and c (end-call! c))))
  (when ended? (set-stall-ended?! s #t))
  ended?)

;; A stretch of work: the thread at it, when it began, how long it may last, or #f, and what is told. work: the stretch now, or #f. wake: posted when
;; one begins and the watching thread sleeps, so that an idle program has no thread that wakes.
(struct stretch (thread [began #:mutable] limit action))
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
  (define watched? (or limit (shortest-limit)))
  (set-watchdog-work! d (and watched? (stretch (current-thread) (now d) limit (current-watchdog-action))))
  (when watched?
    (unless (watchdog-watcher d)
      ;; of no program's custodian: it outlives whoever opened the first window
      (set-watchdog-watcher! d (parameterize ([current-custodian host-custodian]) (thread (lambda () (watch d))))))
    (when (watchdog-asleep? d)
      (set-watchdog-asleep?! d #f)
      (semaphore-post (watchdog-wake d)))))

(define (watchdog-rest! d) (set-watchdog-work! d #f))

;; Looks when the stretch it saw would be over its limit, or an owner's call in it; goes to sleep when there is nothing to wait for.
;; reported: the stretch whose limit was over and told of.
(define (watch d)
  (let loop ([reported #f])
    (define s (watchdog-work d))
    (define least (shortest-limit))
    (define left (and s (stretch-limit s) (not (eq? s reported)) (- (+ (stretch-began s) (stretch-limit s)) (now d))))
    (cond
      [(or (not s) (thread-dead? (stretch-thread s)) (not (or left least)))
       (set-watchdog-asleep?! d #t)
       ;; a stretch that began between the look and the line above posted nothing
       (when (eq? (watchdog-work d) s) (semaphore-wait (watchdog-wake d)))
       (loop reported)]
      [(and least (overdue-call (now d)))
       => (lambda (c)
            (define told (stall (stretch-thread s) (- (now d) (or (call-seen c) (now d))) c #t #f))
            (set-call-seen! c (now d))     ; told of again when it goes on for as long again
            (tell s told)
            (when (stall-ended? told) (set-stretch-began! s (now d)))
            (loop reported))]
      [(and left (<= left 0))
       (define told (stall (stretch-thread s) (- (now d) (stretch-began s)) (innermost-call) #f #f))
       (tell s told)
       (cond [(stall-ended? told) (set-stretch-began! s (now d)) (loop reported)]
             [else (loop s)])]
      [else
       (sync ((clock-alarm (watchdog-clock d)) (if (and left least) (min left least) (or left least))))
       (loop reported)])))
;; The outermost of the calls at work that is over its owner's limit, or #f. One that was not seen before is over it that long from now.
(define (overdue-call at)
  (let up ([c (innermost-call)] [found #f])
    (cond
      [(not c) found]
      [else
       (define o (invocation-owner (call-invocation c)))
       (define limit (and o (owner-limit o)))
       (when (and limit (not (call-seen c))) (set-call-seen! c at))
       (up (call-outer c) (if (and limit (>= (- at (or (call-seen c) at)) limit)) c found))])))

(define (tell s told)
  (with-handlers ([void (lambda (e) (log-rally-error "the watchdog's action failed: ~a" (if (exn? e) (exn-message e) e)))])
    ((stretch-action s) told)))
(define (report-stall s)
  (define ms (inexact->exact (round (stall-ms s))))
  (define i (stall-invocation s))
  (define at (where-is (stall-thread s)))
  (cond
    [(stall-overdue? s)
     (end-stalled-call! s)
     (log-rally-error "a call has taken ~a ms, longer than its owner's limit, and is ended: ~a; it was at:~a" ms (invocation->string i) at)]
    [else
     (log-rally-error "the interface thread has not taken a turn for ~a ms~a; it is at:~a"
                      ms (if i (format ", at ~a" (invocation->string i)) "") at)]))
(define current-watchdog-action (make-parameter report-stall (program-only 'current-watchdog-action) 'current-watchdog-action))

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
    (define (advance! ms #:settle [settle settle])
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
  (require rackunit (submod ".." clock) "../../base/interface-thread.rkt")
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
    (watchdog-rest! d))

  ;; ---- owners' limits and ending ----
  (define (forever) (let loop () (loop)))
  ;; Runs body as an interface thread's turn under a new watchdog, moving its clock on by step until body is done: -> its result
  (define (in-turn step body #:limit [limit #f] #:action [action report-stall])
    (define-values (d advance!) (dog-and-clock))
    (define result #f)
    (define t
      (thread (lambda ()
                (claim-interface-thread!)
                (parameterize ([current-watchdog-limit limit] [current-watchdog-action action])
                  (watchdog-work! d)
                  (set! result (call-in-turn #t body))
                  (watchdog-rest! d)))))
    ;; the thread is busy, so there is no idle moment to wait for
    (let loop () (unless (sync/timeout 0.02 t) (advance! step #:settle (lambda () (sleep 0.02))) (loop)))
    result)
  (test-case "an owner's call over its limit is ended with its default, and the rest of the turn goes on"
    (define o (make-owner 'notes #:limit 40))
    (define result #f)
    (define seen (reports (lambda ()
                            (set! result (in-turn 25 (lambda ()
                                                       (list (invoke-callback #:owner o #:name 'on-change #:default 'ended forever)
                                                             (invoke-callback #:owner o (lambda () 'next)))))))))
    (check-equal? result '(ended next))
    (check-not-false (for/or ([m (in-list seen)]) (regexp-match? #rx"longer than its owner's limit, and is ended: on-change, owner notes" m)) (format "~s" seen))
    (close-owner! o))
  (test-case "the program's own call is ended by its own action only, which is told of the call"
    (define told '())
    (define (act s)
      (set! told (cons (list (invocation-name (stall-invocation s)) (stall-overdue? s) (>= (stall-ms s) 40)) told))
      (end-stalled-call! s))
    (check-equal? (in-turn 25 #:limit 40 #:action act (lambda () (invoke-callback #:name 'on-press #:default 'ended forever))) 'ended)
    (check-equal? told '((on-press #f #t))))
  (test-case "a turn with no call at work has nothing to end"
    (define ends '())
    (in-turn 25 #:limit 40 #:action (lambda (s) (set! ends (cons (list (stall-invocation s) (end-stalled-call! s)) ends)))
             ;; busy until the watchdog has told of it, however slow the computer is, and 30 s at most
             (lambda ()
               (define until (+ (current-inexact-monotonic-milliseconds) 30000))
               (let loop () (when (and (null? ends) (< (current-inexact-monotonic-milliseconds) until)) (loop)))))
    (check-equal? ends '((#f #f))))
  (test-case "an action that fails is logged, and the watchdog goes on"
    (define-values (d advance!) (dog-and-clock))
    (define seen (reports (lambda ()
                            (parameterize ([current-watchdog-limit 20] [current-watchdog-action (lambda (_) (error "refused"))])
                              (for ([_ 2]) (watchdog-work! d) (advance! 50) (watchdog-rest! d) (advance! 30))))))
    (check-equal? (length seen) 2)
    (check-regexp-match #rx"action failed: refused" (car seen))))
