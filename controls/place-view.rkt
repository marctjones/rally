#lang racket/base
;; place-view (layer 4; docs/DESIGN.md §11, C3; rally #129): shows a view described in another place.
;;
;;   (place-view ch #:grow 1)
;;
;; The other place puts descriptions (view-data.rkt) on its end of the channel; each takes the last
;; one's place. What happens in the view goes back as view-events:
;;
;;   (define (main ch)                                 ; in the other place
;;     (let loop ([n 0])
;;       (place-channel-put ch (button/data (format "Pressed ~a times" n) #:action 'press))
;;       (match (place-channel-get ch) [(view-event 'press _ _) (loop (add1 n))])))
;;
;; Nothing else crosses: a description is checked where it is drawn (data-view.rkt), and one that is
;; malformed is reported and changes nothing. The two sides never wait for each other. When
;; descriptions come faster than they are drawn, only the latest is.
;;
;; A thread reads the channel while the view is in a root. Out of one, descriptions wait on the
;; channel; the last of them is drawn when the view is back.
(require racket/contract/base racket/place
         "../element.rkt" "../signal.rkt" "../view-data.rkt" "../elements/signal-view.rkt" "base.rkt" "data-view.rkt")
(provide (contract-out [place-view (unconstrained-domain-> signal-view?)]))

(define place-view
  (control-procedure 'place-view signal-view-type '()
    (lambda (opts pass ch)
      (unless (place-channel? ch) (raise-argument-error 'place-view "place-channel?" ch))
      (define described (signal (column/data)))
      (while-attached! (pass data-view #:on-event (lambda (e) (place-channel-put ch e)) described)
                       (lambda () (read-into! described ch))))))

;; Posts what arrives on ch to described, on a thread of its own, until the procedure it gives is
;; called. That waits for a description already taken off the channel to be posted: none is lost.
(define (read-into! described ch)
  (define done (make-semaphore))
  (define arrived (wrap-evt ch box))
  (define reader
    (thread (lambda ()
              (let loop ()
                (define b (sync arrived (wrap-evt done (lambda (_) #f))))
                (when b
                  (signal-post! described (latest ch (unbox b)))
                  (loop))))))
  (lambda () (semaphore-post done) (thread-wait reader)))

;; v, or the last of what else is already waiting on ch.
(define (latest ch v)
  (define next (sync/timeout 0 (wrap-evt ch box)))
  (if next (latest ch (unbox next)) v))
