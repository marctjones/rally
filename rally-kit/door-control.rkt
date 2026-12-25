#lang racket/base
;; The person's side of a door (rally #441): for an application that lets other programs, such as an AI model's tools, read and use its
;; windows (rally/door), but only while the person wants that, and only those that the person let in.
;;
;;   (define outside (make-door-control "Notes" (lambda () (list w))))
;;   (door-switch outside)      for the settings: "Let other programs use Notes". Turning it on asks first, and says what it means
;;   (door-sign outside)        for the top of each window: it shows while the door is open, says who is in, and has a button that ends it
;;   (door-control-open? c)     a signal: whether the door is open     (door-control-close! c)   closes it, and lets go of all who are in
;;
;; The door is closed when the application starts: nothing is kept from one time to the next. A program that comes is asked about once,
;; with the name that it gives, which may be allowed, allowed to read only, or refused. The alerts are the system's: a program that is in
;; cannot answer them. It cannot use the switch or the sign either.
;;
;; A module of its own, not in rally-kit: an application that has no use for it does not carry a door.
(require racket/contract/base racket/string "../rally/main.rkt" "../rally/element.rkt" "../rally/door.rkt" "words.rkt" "private/parts.rkt" "private/asked-switch.rkt")
(provide
 (contract-out
  [make-door-control (->* (string? (-> (listof window?))) (#:directory (or/c #f path-string?)) door-control?)]
  [door-control? (-> any/c boolean?)]
  [door-control-open? (-> door-control? signal?)]
  [door-control-clients (-> door-control? signal?)]
  [door-control-close! (-> door-control? void?)]
  [door-switch (-> door-control? element?)]
  [door-sign (-> door-control? element?)]))

;; door: a signal of the open one, or #f
(struct door-control (name windows directory door open? clients))
(define (make-door-control name windows #:directory [directory #f])
  (define door (signal #f))
  (door-control name windows directory door
                (computed (lambda () (and (signal-ref door) #t)))
                (computed (lambda () (define d (signal-ref door)) (if d (signal-ref (door-clients d)) '())))))

(define (open! c)
  (define name (door-control-name c))
  (define (ask-person who answer)
    (ask ((door-control-windows c)) (kit-word 'let-in who name) (kit-word 'let-in-detail name)
         (list (kit-word 'allow) (kit-word 'read-only) (kit-word 'refuse)) 2
         (lambda (n) (answer (case n [(0) 'act] [(1) 'read] [else 'refuse])))))
  (unless (signal-peek (door-control-door c))
    (define windows (door-control-windows c))
    (signal-set! (door-control-door c)
                 (if (door-control-directory c)
                     (open-door windows #:name name #:ask ask-person #:directory (door-control-directory c))
                     (open-door windows #:name name #:ask ask-person)))))
(define (door-control-close! c)
  (define d (signal-peek (door-control-door c)))
  (when d
    (signal-set! (door-control-door c) #f)
    (door-close! d)))

(define (door-switch c)
  (define name (door-control-name c))
  (asked-switch (kit-word 'let-programs name) (door-control-open? c) #:windows (door-control-windows c)
                #:message (kit-word 'let-programs-ask name) #:detail (kit-word 'let-programs-detail name)
                #:yes (kit-word 'turn-on) #:turn (lambda (on?) (if on? (open! c) (door-control-close! c)))))

(define (door-sign c)
  (define name (door-control-name c))
  (define said
    (computed (lambda ()
                (define in (signal-ref (door-control-clients c)))
                (if (null? in) (kit-word 'programs-may name) (kit-word 'programs-in name (string-join in ", "))))))
  (door-read-only
   (row #:gap 10 #:padding 8 #:align 'center #:live 'polite #:visible? (door-control-open? c)
        #:backdrop (ground #:fill 'surface #:line 'caution #:radius 6)
        (icon 'warning #:name (kit-word 'caution) #:foreground 'caution)
        (text said #:grow 1 #:wrap? #t)
        (button (kit-word 'stop) #:action (lambda () (door-control-close! c))))))
