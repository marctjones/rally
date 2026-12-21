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
;; A thread reads the channel. It belongs to the custodian that is current when the view is made.
(require racket/contract/base racket/place
         "../signal.rkt" "../view-data.rkt" "../elements/signal-view.rkt" "base.rkt" "data-view.rkt")
(provide (contract-out [place-view (unconstrained-domain-> signal-view?)]))

(define place-view
  (control-procedure 'place-view signal-view-type '()
    (lambda (opts pass ch)
      (unless (place-channel? ch) (raise-argument-error 'place-view "place-channel?" ch))
      (define described (signal (column/data)))
      (void (thread (lambda ()
                      (let loop ()
                        (signal-post! described (latest ch (sync ch)))
                        (loop)))))
      (pass data-view #:on-event (lambda (e) (place-channel-put ch e)) described))))

;; v, or the last of what else is already waiting on ch.
(define (latest ch v)
  (define next (sync/timeout 0 (wrap-evt ch box)))
  (if next (latest ch (unbox next)) v))
