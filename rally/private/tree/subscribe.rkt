#lang racket/base
;; What a view hears while it is shown (layer 1; docs/DESIGN.md §5, "Lifetimes"; rally #140).
;;
;;   (subscribe! el evt proc)            while el is in a root, calls (proc v) for each value v that
;;                                       evt gives: a channel, a timer, a place, a file watcher
;;   (subscribe! el evt proc #:once? #t) for the first only
;;
;; evt is waited for on a thread of the subscription's own, and proc runs on the interface thread,
;; through the invoker, so it may set signals and change elements. Values keep their order and each
;; one taken from evt reaches proc, those taken as el leaves included. When the interface thread falls
;; behind, evt is not asked for more: the values wait where they come from.
(require "../base/contract.rkt" "element.rkt" "signal.rkt" "invoker.rkt")
(provide (contract-out [subscribe! (->* (element? evt? procedure?) (#:once? any/c) element?)]))

(define (subscribe! el evt proc #:once? [once? #f])
  (define heard? #f)
  (define (hear . vs) (set! heard? #t) (apply proc vs))
  (while-attached! el (lambda () (unless (and once? heard?) (listen el evt hear once?)))))

;; How many values may wait for the interface thread.
(define room-for 100)

;; Starts to wait for evt, and gives the procedure that ends it. calls: what arrived and is not yet
;; heard, newest first, each a thunk. bell: a signal that is posted to for each, so that the host
;; wakes and hears them on its thread.
(define (listen el evt proc once?)
  (define calls (box '()))
  (define bell (signal #f #:equal? (lambda (a b) #f)))
  (define room (make-semaphore room-for))
  (define done (make-semaphore))
  (define done-evt (wrap-evt (semaphore-peek-evt done) (lambda (_) #f)))
  (define arrival (wrap-evt evt (lambda vs (lambda () (apply proc vs)))))
  (define (add! call)
    (let loop ()
      (define old (unbox calls))
      (unless (box-cas! calls old (cons call old)) (loop)))
    (signal-post! bell #t))
  (define (hear-all!)
    (define arrived (let loop () (define old (unbox calls)) (if (box-cas! calls old '()) (reverse old) (loop))))
    (for ([call (in-list arrived)])
      (semaphore-post room)
      (invoke-callback #:element el #:name 'subscribe! call)))
  (define reader
    (thread
     (lambda ()
       ;; an evt whose own procedures raise is reported as a callback's raise is, and heard no more
       (with-handlers ([void (lambda (e) (add! (lambda () (raise e))))])
         (let loop ()
           (define call (and (sync room done-evt) (sync arrival done-evt)))
           (when call
             (add! call)
             (unless once? (loop))))))))
  (define stop-bell (signal-observe! bell (lambda (_) (hear-all!))))
  (lambda ()
    (semaphore-post done)
    (thread-wait reader)      ; so that a value it has taken is heard
    (stop-bell)
    (hear-all!)))
