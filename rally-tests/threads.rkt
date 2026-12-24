#lang racket/base
;; Waiting for the other threads of a test, instead of sleeping for as long as they might need.
;;
;;   (others-rest)   returns when no other thread of this process can go on: each has ended, or waits for something, a
;;       timer included. Another place's threads are not seen
(provide others-rest)
(define (others-rest) (void (sync (system-idle-evt))))

(module+ test
  (require rackunit)
  (test-case "a thread that works is waited for, and one that waits is not"
    (define done 0)
    (define gate (make-semaphore))
    (void (thread (lambda () (for ([_ 200]) (sleep 0) (set! done (add1 done))) (semaphore-wait gate) (set! done 'more))))
    (others-rest)
    (check-equal? done 200)
    (semaphore-post gate)
    (others-rest)
    (check-equal? done 'more)))
