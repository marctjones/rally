#lang racket/base
;; What an input method is composing in a window, as each backend keeps it (layer 3, rally #471): the system asks for it, and a
;; field must be told that it ended exactly when there was one. An owner is the window's handle, and post! queues a host event.
;;
;;   (make-composition)                       nothing is being composed
;;   (composition-text c) (composition-start c) (composition-length c)      the text, "" for none, and its selected part, in characters
;;   (composing? c)
;;   (compose! c owner post! text start length)   it is this now; "" ends it. Without one before, "" says nothing
;;   (commit! c owner post! text)             it is over, and this is what was typed
;;   (end-composition! c owner post!)         it was given up, which is told if there was one
;;   (forget-composition! c)                  the same, told to nobody
(require racket/contract/base "backend.rkt")
(define post/c (-> host-event? any))
(provide
 (contract-out
  [composition? (-> any/c boolean?)]
  [make-composition (-> composition?)]
  [composition-text (-> composition? string?)]
  [composition-start (-> composition? exact-nonnegative-integer?)]
  [composition-length (-> composition? exact-nonnegative-integer?)]
  [composing? (-> composition? boolean?)]
  [compose! (-> composition? any/c post/c string? exact-nonnegative-integer? exact-nonnegative-integer? any)]
  [commit! (-> composition? any/c post/c string? any)]
  [end-composition! (-> composition? any/c post/c any)]
  [forget-composition! (-> composition? any)]))

(struct composition (text start length) #:mutable)
(define (make-composition) (composition "" 0 0))
(define (composing? c) (not (string=? (composition-text c) "")))
(define (set-to! c text start length)
  (set-composition-text! c text) (set-composition-start! c start) (set-composition-length! c length))
(define (forget-composition! c) (set-to! c "" 0 0))

(define (compose! c owner post! text start length)
  (when (or (composing? c) (not (string=? text "")))
    (set-to! c text start length)
    (post! (host-text owner 'compose text start length))))
(define (commit! c owner post! text)
  (forget-composition! c)
  (post! (host-text owner 'commit text 0 0)))
(define (end-composition! c owner post!) (compose! c owner post! "" 0 0))

(module+ test
  (require rackunit)
  (define told '())
  (define (post! e) (set! told (cons (list (host-text-type e) (host-text-text e)) told)))
  (define-syntax-rule (tells body) (begin (set! told '()) body (reverse told)))
  (define c (make-composition))
  (test-case "an end is told once, and only of a composition that there was"
    (check-equal? (tells (end-composition! c 'w post!)) '())
    (check-equal? (tells (compose! c 'w post! "に" 0 1)) '((compose "に")))
    (check-equal? (list (composition-text c) (composition-start c) (composition-length c) (composing? c)) '("に" 0 1 #t))
    (check-equal? (tells (begin (end-composition! c 'w post!) (compose! c 'w post! "" 0 0))) '((compose "")))
    (check-false (composing? c)))
  (test-case "what is committed ends the composition without a word of its own"
    (compose! c 'w post! "に" 0 1)
    (check-equal? (tells (begin (commit! c 'w post! "二") (end-composition! c 'w post!))) '((commit "二"))))
  (test-case "one that is forgotten is told to nobody"
    (compose! c 'w post! "に" 0 1)
    (check-equal? (tells (begin (forget-composition! c) (end-composition! c 'w post!))) '())))
