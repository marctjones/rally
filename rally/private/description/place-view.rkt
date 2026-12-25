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
;; descriptions come faster than they are drawn, only the latest good one is, but for what a grid's cells and an editor's edits
;; need of the others (description-view.rkt).
;;
;; They are checked on the subscription's thread, so that an author who sends without a pause does not hold up the interface with
;; it, and at most description/view-queue.rkt's `most` wait for the interface: more are joined. Of what is malformed as many are
;; reported at a time. What has not been read is the channel's, which has no bound.
;;
;; The channel is read while the view is in a root (subscribe.rkt). Out of one, descriptions wait on the
;; channel; the last of them is drawn when the view is back.
(require racket/contract/base racket/place
         "../tree/element-author.rkt" (only-in "../tree/element.rkt" own-signal!) "../tree/property.rkt" (only-in "../tree/keys.rkt" key-spec/c) "../tree/signal.rkt" "../tree/invoker.rkt" "../tree/subscribe.rkt" "describe.rkt" "view-kinds.rkt" "view-queue.rkt"
         "../elements/signal-view.rkt" "../paint-kit/base.rkt" "description-view.rkt")
(provide place-view)

(define-control place-view signal-view-type
  (properties [kept-keys '() #:contract (listof key-spec/c)])
  (lambda (opts pass ch)
    (unless (place-channel? ch) (raise-argument-error 'place-view "place-channel?" ch))
    (define described (signal (column/data)))
    ;; What has come and is not heard yet. The subscription's thread fills these and the interface thread empties them.
    (define arrived (box empty-queue))
    (define refused (box '()))                     ; the exceptions of malformed ones, newest first
    (define (add! v)
      (with-handlers ([exn:fail? (lambda (e) (change! refused (lambda (es) (if (< (length es) most) (cons e es) es))))])
        (define c (weigh-view v))
        (change! arrived (lambda (q) (queue-add q c)))))
    (define (hear! _)
      (for ([e (in-list (reverse (change! refused (lambda (_) '()))))]) (invoke-callback #:element el #:name 'description raise e))
      (for ([c (in-list (queue-list (change! arrived (lambda (_) empty-queue))))]) (invoke-callback #:element el #:name 'description signal-set! described c)))
    (define el (pass description-view #:kept-keys (hash-ref opts '#:kept-keys) #:on-event (lambda (e) (place-channel-put ch e)) described))
    (own-signal! el 'described described)   ; made again, it shows the last one: the place does not send it twice
    (subscribe! el (wrap-evt ch (lambda (v) (add! v) (add-waiting! ch add!))) hear!)))

;; Sets b to (f its value), whichever thread else does so too; -> the value it had.
(define (change! b f)
  (define old (unbox b))
  (if (box-cas! b old (f old)) old (change! b f)))

;; What else is already on ch, so that it is drawn once. No more than so many, so that a place that never pauses is drawn too.
(define (add-waiting! ch add!)
  (define waiting (wrap-evt ch box))
  (let loop ([left 1000])
    (define next (and (positive? left) (sync/timeout 0 waiting)))
    (when next (add! (unbox next)) (loop (sub1 left)))))
