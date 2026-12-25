#lang racket/base
;; The queue between a host's callbacks and the driver's loop (layer 3; docs/DESIGN.md §9, rally #465): the one that the Cocoa,
;; GTK and Windows hosts have, and the test backend.
;;
;;   (make-event-queue)      empty
;;   (event-post! q e)       puts a host event in. Any thread may, and a foreign callback: it takes no lock and does not wait
;;   (event-take! q)         what is in it, oldest first, and it is empty then
;;   (event-queue-evt q)     ready while it is not empty; nothing is taken
;;
;; A change is made in atomic mode, so none is lost to a thread that is switched, or killed, in the middle of another.
(require racket/contract/base ffi/unsafe/atomic)
(provide
 (contract-out
  [make-event-queue (-> event-queue?)]
  [event-queue? (-> any/c boolean?)]
  [event-queue-evt (-> event-queue? evt?)])
 event-post! event-take!)      ; called for each event, by each host's own code only

(struct event-queue ([events #:mutable] some evt))     ; events: newest first; some: a semaphore that is posted while there are any
(define (make-event-queue)
  (define some (make-semaphore 0))
  (event-queue '() some (semaphore-peek-evt some)))

(define (event-post! q e)
  (start-atomic)
  (when (null? (event-queue-events q)) (semaphore-post (event-queue-some q)))
  (set-event-queue-events! q (cons e (event-queue-events q)))
  (end-atomic))
(define (event-take! q)
  (start-atomic)
  (define events (reverse (event-queue-events q)))
  (set-event-queue-events! q '())
  (semaphore-try-wait? (event-queue-some q))
  (end-atomic)
  events)

(module+ test
  (require rackunit)
  (test-case "events come out in order, once, and the evt says when there are any"
    (define q (make-event-queue))
    (define (ready?) (and (sync/timeout 0 (event-queue-evt q)) #t))
    (check-false (ready?))
    (for ([i 3]) (event-post! q i))
    (check-true (ready?))
    (check-true (ready?) "asking takes nothing")
    (check-equal? (event-take! q) '(0 1 2))
    (check-false (ready?))
    (check-equal? (event-take! q) '())
    (event-post! q 'again)
    (check-true (ready?)))
  (test-case "none is lost when many threads post while one takes"
    (define q (make-event-queue))
    (define posting (for/list ([t 8]) (thread (lambda () (for ([i 2000]) (event-post! q (cons t i)))))))
    (define got
      (let loop ([got '()])
        (define now (append (reverse (event-take! q)) got))
        (cond [(andmap thread-dead? posting) (append (reverse (event-take! q)) now)]
              [else (sleep 0) (loop now)])))
    (check-equal? (length got) 16000)
    (for ([t 8]) (check-equal? (for/list ([e (in-list (reverse got))] #:when (eqv? (car e) t)) (cdr e)) (for/list ([i 2000]) i)))))
