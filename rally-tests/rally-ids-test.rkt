#lang racket/base
;; Ids are given once, whichever threads make things at the same time, and signals are the interface thread's to read (rally #780). On 0.81 threads
;; with a core of their own got the same id for two elements, and another thread could read and observe a signal.
(require rackunit "../rally/private/tree/element.rkt" "../rally/private/tree/signal.rkt" "../rally/private/elements/text.rkt"
         "../rally/private/base/interface-thread.rkt")

(define each 50000)
(define (made-on-four-threads make id-of)
  (define got (for/list ([_ 4]) (make-vector each #f)))
  (for-each thread-wait
            (for/list ([v (in-list got)])
              (thread #:pool 'own (lambda () (for ([i (in-range each)]) (vector-set! v i (id-of (make))))))))
  (define seen (make-hasheqv))
  (for* ([v (in-list got)] [id (in-vector v)]) (hash-set! seen id #t))
  (hash-count seen))

;; a signal's id is not public: observers are told in the order of their ids, and each observer takes one from the same counter
(test-case "four threads with a core each make 50,000 elements each, and no id is given twice"
  (check-equal? (made-on-four-threads (lambda () (make-element text-type)) element-id) (* 4 each)))
(test-case "elements and what else is numbered share the counter: ids taken beside elements that other threads make differ too"
  (check-equal? (made-on-four-threads (lambda () (signal 0) (fresh-element-id)) values) (* 4 each)))

(define (elsewhere thunk)
  (define answer #f)
  (thread-wait (thread (lambda () (set! answer (with-handlers ([exn:fail? exn-message]) (thunk) 'done)))))
  answer)

;; The interface thread here is a thread of the test's own, so that when it ends there is none again for the tests that follow.
(test-case "with no interface thread any thread reads and observes; with one, another thread is told what to do instead"
  (define s (signal 1))
  (define twice (computed (lambda () (* 2 (signal-ref s)))))
  (define readers (list (cons 'signal-ref (lambda () (signal-ref twice))) (cons 'signal-peek (lambda () (signal-peek twice)))
                        (cons 'signal-observe! (lambda () ((signal-observe! twice void))))
                        (cons 'signal-observe-weakly! (lambda () ((signal-observe-weakly! twice void))))))
  (for ([r (in-list readers)]) (check-equal? (elsewhere (cdr r)) 'done))
  (define told
    (let ([told #f])
      (thread-wait
       (thread (lambda ()
                 (define mine? (claim-interface-thread!))
                 (define answers
                   (for/list ([r (in-list readers)])
                     (define here (with-handlers ([exn:fail? exn-message]) ((cdr r)) 'done))
                     (signal-set! s (add1 (signal-peek s)))            ; stale, so reading it would compute it
                     (list (car r) here (elsewhere (cdr r)))))
                 (define observers (signal-observer-count twice))
                 (define posted (elsewhere (lambda () (signal-post! s 10))))
                 (run-posted-signals!)
                 (set! told (list mine? answers observers posted (signal-ref twice))))))
      told))
  (check-true (car told))
  (for ([a (in-list (cadr told))])
    (check-equal? (cadr a) 'done)
    (check-regexp-match (regexp (format "^~a: this thread is not the interface thread.*call-now.*signal-post!" (car a))) (caddr a)))
  (check-equal? (cddr told) '(0 done 20) "nothing was observed from the other thread, and a post is still any thread's")
  (check-false (interface-thread)))
