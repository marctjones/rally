#lang racket/base
;; Ends a process that holds more memory than it may, where the system does not do so itself: macOS, and Linux without systemd.
;;
;;   (watch-memory sp limit used-by)   looks every `watchdog-interval` seconds; used-by: pid -> bytes, or #f when that can't be told
;;                                     -> a procedure to call once the process has ended: whether this is what ended it
;;
;; It polls, so a burst between two looks can overshoot (rally #47).
(require racket/contract/base "spawn.rkt")
(provide (contract-out [watchdog-interval (parameter/c (and/c real? positive?))]
                       [watch-memory (-> subprocess? exact-positive-integer? (-> exact-nonnegative-integer? (or/c #f exact-nonnegative-integer?)) (-> boolean?))]))

(define watchdog-interval (make-parameter 0.05))

(define (watch-memory sp limit used-by)
  (define ended? #f)
  (define pid (subprocess-pid sp))
  (define watching
    (thread-apart
     (lambda ()
       (let loop ()
         (unless (sync/timeout (watchdog-interval) sp)
           (define used (used-by pid))
           (cond [(and used (> used limit)) (set! ended? #t) (subprocess-kill sp #t)]
                 [else (loop)]))))))
  (lambda () (thread-wait watching) ended?))
