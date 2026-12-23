#lang racket/base
;; place-view (layer 4; docs/DESIGN.md §11, C3; rally #129): shows a view described in another place.
;;
;;   (place-view ch #:grow 1)
;;
;; The other place puts descriptions (describe.rkt) on its end of the channel; each takes the last
;; one's place. What happens in the view goes back as view-events:
;;
;;   (define (main ch)                                 ; in the other place
;;     (let loop ([n 0])
;;       (place-channel-put ch (button/data (format "Pressed ~a times" n) #:action 'press))
;;       (match (place-channel-get ch) [(view-event 'press _ _) (loop (add1 n))])))
;;
;; Nothing else crosses: each description is checked as it arrives, and one that is malformed is reported
;; and changes nothing, whatever arrives with it. The two sides never wait for each other. When
;; descriptions come faster than they are drawn, only the latest good one is.
;;
;; The channel is read while the view is in a root (subscribe.rkt). Out of one, descriptions wait on the
;; channel; the last of them is drawn when the view is back.
(require racket/contract/base racket/place
         "../private/element-author.rkt" (only-in "../private/element.rkt" own-signal!) "../property.rkt" (only-in "../keys.rkt" key-spec/c) "../signal.rkt" "../invoker.rkt" "../subscribe.rkt" "../describe.rkt" "../private/view-kinds.rkt"
         "../elements/signal-view.rkt" "base.rkt" "description-view.rkt")
(provide place-view)

(define-control place-view signal-view-type
  (properties [kept-keys '() #:contract (listof key-spec/c)])
  (lambda (opts pass ch)
    (unless (place-channel? ch) (raise-argument-error 'place-view "place-channel?" ch))
    (define described (signal (column/data)))
    (define (take! v) (signal-set! described (check-view v)))
    (define el (pass description-view #:kept-keys (hash-ref opts '#:kept-keys) #:on-event (lambda (e) (place-channel-put ch e)) described))
    (own-signal! el 'described described)   ; made again, it shows the last one: the place does not send it twice
    (subscribe! el
                (wrap-evt ch (lambda (v) (cons v (waiting-on ch))))
                (lambda (vs) (for ([v (in-list vs)]) (invoke-callback take! v))))))

;; What else is already on ch, oldest first: taken together, it is drawn once. No more than `most`, so
;; that a place that never pauses is drawn too.
(define most 1000)
(define (waiting-on ch)
  (define waiting (wrap-evt ch box))
  (let loop ([left most])
    (define next (and (positive? left) (sync/timeout 0 waiting)))
    (if next (cons (unbox next) (loop (sub1 left))) '())))
