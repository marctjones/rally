#lang racket/base
;; A watchdog for a stuck interface thread (layer 3; rally #368). The loop's thread says when a turn's work begins and
;; ends. When one has lasted longer than the limit, the log gets an error (topic rally), which Racket prints unless told
;; otherwise, that says for how long and where that thread is, once for each such stretch of work.
;;
;;   (current-watchdog-limit)   milliseconds, or #f for no watchdog. At first 2000 where the program runs from its
;;       source or compiled files, and #f in an executable that raco exe made: a shipped program chooses. The loop's
;;       thread reads it at each turn
;;   (make-watchdog)            one for each loop. Its thread starts with the first turn that has a limit
;;   (watchdog-work! d) (watchdog-rest! d)    the calling thread begins a stretch of work, or waits for events from now on;
;;       watchdog-rest! says whether it was at work, for a loop inside a loop to go back to it
;;
;; It sees what Racket's scheduler can see. A foreign call that does not return stops this thread too, and is not reported.
(require racket/contract/base racket/string ffi/unsafe/custodian)
(provide (contract-out
          [current-watchdog-limit (parameter/c (or/c #f (and/c real? positive?)))]
          [make-watchdog (-> watchdog?)]
          [watchdog? (-> any/c boolean?)]
          [watchdog-work! (-> watchdog? void?)]
          [watchdog-rest! (-> watchdog? boolean?)]))

(define-logger rally)

;; raco exe names an embedded module with a symbol; a module that came from a file has a path
(define from-files? (path? (variable-reference->module-source (#%variable-reference))))
(define current-watchdog-limit (make-parameter (and from-files? 2000) #f 'current-watchdog-limit))

;; A stretch of work: the thread at it, when it began and how long it may last. work: the stretch now, or #f. wake: posted when
;; one begins and the watching thread sleeps, so that an idle program has no thread that wakes.
(struct stretch (thread began limit))
(struct watchdog ([work #:mutable] [watcher #:mutable] [asleep? #:mutable] wake))
(define (make-watchdog) (watchdog #f #f #t (make-semaphore 0)))

(define (now) (current-inexact-monotonic-milliseconds))

(define (watchdog-work! d)
  (define limit (current-watchdog-limit))
  (set-watchdog-work! d (and limit (stretch (current-thread) (now) limit)))
  (when limit
    (unless (watchdog-watcher d)
      ;; of no program's custodian: it outlives whoever opened the first window
      (set-watchdog-watcher! d (parameterize ([current-custodian (make-custodian-at-root)]) (thread (lambda () (watch d))))))
    (when (watchdog-asleep? d)
      (set-watchdog-asleep?! d #f)
      (semaphore-post (watchdog-wake d)))))

(define (watchdog-rest! d)
  (begin0 (and (watchdog-work d) #t)
          (set-watchdog-work! d #f)))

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
       (define left (- (+ (stretch-began s) (stretch-limit s)) (now)))
       (cond [(positive? left) (sleep (/ left 1000.0)) (loop reported)]
             [else (report s) (loop s)])])))

(define (report s)
  (log-rally-error "the interface thread has not taken a turn for ~a ms; it is at:~a"
                   (inexact->exact (round (- (now) (stretch-began s))))
                   (where-is (stretch-thread s))))

;; The innermost calls that thread is in, one a line, as an error message shows them.
(define (where-is t)
  (string-append*
   (for/list ([c (in-list (continuation-mark-set->context (continuation-marks t)))] [_ (in-range 16)])
     (define at (cdr c))
     (format "\n   ~a~a" (or (car c) "...")
             (if at (format " ~a:~a:~a" (srcloc-source at) (srcloc-line at) (srcloc-column at)) "")))))

(module+ test
  (require rackunit)
  ;; the errors logged while body runs, and for a moment after
  (define (reports body)
    (define r (make-log-receiver (current-logger) 'error 'rally))
    (body)
    (let loop ([seen '()])
      (define v (sync/timeout 0.05 r))
      (if v (loop (cons (vector-ref v 1) seen)) (reverse seen))))
  (define (stuck-in-here ms) (sync (alarm-evt (+ (current-inexact-milliseconds) ms))) (void))
  (define-syntax-rule (with-limit ms body ...) (parameterize ([current-watchdog-limit ms]) body ...))

  (test-case "work over the limit is reported once, with where the thread is"
    (define d (make-watchdog))
    (define seen (reports (lambda () (with-limit 30 (watchdog-work! d) (stuck-in-here 200) (watchdog-rest! d)))))
    (check-equal? (length seen) 1)
    (check-regexp-match #rx"has not taken a turn for [0-9]+ ms" (car seen))
    (check-regexp-match #rx"watchdog.rkt" (car seen)))
  (test-case "each stretch is reported, and one after a rest too"
    (define d (make-watchdog))
    (define seen (reports (lambda () (with-limit 20 (for ([_ 3]) (watchdog-work! d) (stuck-in-here 100) (watchdog-rest! d) (sleep 0.03))))))
    (check-equal? (length seen) 3))
  (test-case "short work, waiting, and a limit of #f are not reported"
    (define d (make-watchdog))
    (check-equal? (reports (lambda () (with-limit 500 (for ([_ 20]) (watchdog-work! d) (sleep 0.001) (watchdog-rest! d)) (sleep 0.05)))) '())
    (check-equal? (reports (lambda () (with-limit #f (watchdog-work! d) (stuck-in-here 60) (watchdog-rest! d)))) '()))
  (test-case "a rest says whether there was work"
    (define d (make-watchdog))
    (with-limit 1000
      (check-false (watchdog-rest! d)) (watchdog-work! d) (check-true (watchdog-rest! d)) (check-false (watchdog-rest! d))))
  (test-case "a thread that was killed at work is not stuck"
    (define d (make-watchdog))
    (define t (thread (lambda () (with-limit 20 (watchdog-work! d) (sleep 100)))))
    (sleep 0.005) (kill-thread t)
    (check-equal? (reports (lambda () (sleep 0.05))) '())))
