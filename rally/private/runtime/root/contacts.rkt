#lang racket/base
;; The pointers that are down, and what the pointer is over.
(require "../../tree/element.rkt" "../../mechanisms/input.rkt" "../../mechanisms/touch.rkt" "state.rkt" "route.rkt")
(provide contact-with captured-by add-contact! drop-contact! held? let-go! release-captures! claim! set-hover! hoverable hover-at! tell-left!)

;; Each pointer that is down has a press of its own, by its id: what it was pressed on hears its moves until it is released.
(define (contact-with r id) (hash-ref (root-contacts r) id #f))
(define (captured-by r id) (let ([c (contact-with r id)]) (and c (eq? (contact-kind c) 'press) (contact-element c))))
(define (add-contact! r c) (set-root-contacts! r (hash-set (root-contacts r) (contact-id c) c)))
(define (drop-contact! r id) (set-root-contacts! r (hash-remove (root-contacts r) id)))
(define (held? r el) (for/or ([c (in-hash-values (root-contacts r))]) (eq? (contact-element c) el)))
;; c is no longer on what it was pressed on, which is pressed no more unless another pointer holds it.
(define (let-go! r c)
  (define el (contact-element c))
  (set-contact-element! c #f)
  (set-contact-drag-from! c #f)
  (unless (eq? (contact-kind c) 'panning) (set-contact-kind! c (if (eq? (contact-kind c) 'press) 'press 'spent)))
  (when (and el (not (held? r el))) (remove-state! el 'pressed)))
;; Presses end without their release, because the pressed element is gone: it left the tree, or the popup
;; it was in closed. It is pressed no more, and the pointer is no one's until the next press.
(define (release-captures! r [which (lambda (el) #t)])
  (for ([c (in-hash-values (root-contacts r))] #:when (and (contact-element c) (which (contact-element c)))) (let-go! r c)))
;; el follows the pointers that are pressed on it or in it, so they drag nothing.
(define (claim! r el)
  (for ([c (in-hash-values (root-contacts r))] #:when (and (contact-element c) (within? (contact-element c) el)))
    (set-contact-drag-from! c #f)))
(define (set-hover! r el)
  (unless (eq? el (root-hover r))
    (define before (root-hover r))
    (when before (remove-state! before 'hover))
    (set-root-hover! r el)
    (when el (add-state! el 'hover))
    ;; told as an event too, for what is lit in a part of it: a list's row, a stepper's half
    (when (still-in r before) (tell-left! r before))))
(define (hoverable target) (and target (element-enabled? target) target))
(define (hover-at! r at) (set-hover! r (and at (hoverable (root-hit r (car at) (cdr at))))))
(define (tell-left! r el) (route! r el (make-pointer-event 'pointer-leave #:x -1 #:y -1)))
