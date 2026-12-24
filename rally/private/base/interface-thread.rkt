#lang racket/base
;; The interface thread (layer 0; docs/DESIGN.md §9, rally #365): the one Racket thread that signals, elements and windows
;; belong to. A process has none until its first window opens or its host's loop turns, and then what a program does is not
;; checked. From then on what changes the interface raises on any other thread.
;;
;;   (claim-interface-thread!) -> boolean?   the calling thread becomes it, unless another one that still runs is
;;   (take-interface-thread!)                it becomes it whatever was: for a loop that a test turns by hand
;;   (interface-thread) -> thread or #f
;;   (on-interface-thread?)                  whether the calling thread is it, or there is none
;;   (check-interface-thread who)            raises on another thread, in the name of who
;;   host-custodian                          for the threads a host keeps: no program's, so none of its custodians ends them
(require racket/contract/base ffi/unsafe/custodian)
(provide (contract-out
          [claim-interface-thread! (-> boolean?)]
          [take-interface-thread! (-> void?)]
          [interface-thread (-> (or/c #f thread?))]
          [on-interface-thread? (-> boolean?)]
          [check-interface-thread (-> symbol? void?)]
          [host-custodian custodian?]))

(define host-custodian (make-custodian-at-root))

;; Swapped whole: no lock that a killed thread could leave held.
(define the-thread (box #f))
(define (interface-thread)
  (define t (unbox the-thread))
  (and t (not (thread-dead? t)) t))
(define (on-interface-thread?)
  (or (eq? (unbox the-thread) (current-thread)) (not (interface-thread))))
(define (claim-interface-thread!)
  (define t (unbox the-thread))
  (cond [(eq? t (current-thread)) #t]
        [(and t (not (thread-dead? t))) #f]
        [else (or (box-cas! the-thread t (current-thread)) (claim-interface-thread!))]))
(define (take-interface-thread!) (set-box! the-thread (current-thread)))

(define (check-interface-thread who)
  (unless (on-interface-thread?)
    (raise-arguments-error
     who "this thread is not the interface thread; give the work to it with call-soon or call-now, or set a signal with signal-post!"
     "this thread" (current-thread) "the interface thread" (interface-thread))))

(module+ test
  (require rackunit)
  (define (elsewhere f) (define v #f) (thread-wait (thread (lambda () (set! v (f))))) v)
  (test-case "with none, every thread may; the first to claim it is it until it ends"
    (check-true (on-interface-thread?))
    (check-true (elsewhere on-interface-thread?))
    (check-true (elsewhere claim-interface-thread!))
    (check-false (interface-thread) "that thread is over")
    (check-true (claim-interface-thread!))
    (check-true (claim-interface-thread!))
    (check-false (elsewhere claim-interface-thread!))
    (check-eq? (interface-thread) (current-thread)))
  (test-case "another thread is told what to do instead"
    (check-not-exn (lambda () (check-interface-thread 'signal-set!)))
    (define e (elsewhere (lambda () (with-handlers ([exn:fail:contract? exn-message]) (check-interface-thread 'signal-set!)))))
    (check-regexp-match #rx"^signal-set!: .*call-soon.*signal-post!" e)))
