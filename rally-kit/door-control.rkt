#lang racket/base
;; The person's side of a door (rally #441): for an application that lets other programs, such as an AI model's tools, read and use its
;; windows (rally/door), but only while the person wants that, and only those that the person let in.
;;
;;   (define outside (make-door-control "Notes" (lambda () (list w))))
;;   (door-switch outside)      for the settings: "Let other programs use Notes". Turning it on asks first, and says what it means
;;   (door-sign outside)        for the top of each window: it shows while the door is open, says who is in, and has a button that ends it
;;   (door-control-open? c)     a signal: whether the door is open     (door-control-close! c)   closes it, and lets go of all who are in
;;
;;   #:operations, #:without     as open-door has them (rally #649): requests of the program's own, and those of Rally's that are left out. The
;;                              questions then say what a program that is let in may do, and offer to let it read and ask only
;;
;; The door is closed when the application starts: nothing is kept from one time to the next. A program that comes is asked about,
;; with the name that it gives, and may be allowed, allowed to read only, or refused. The alerts are the system's: a program that is in
;; cannot answer them. It cannot use the switch or the sign either.
;;
;; A module of its own, not in rally-kit: an application that has no use for it does not carry a door.
(require racket/contract/base racket/string "../rally/main.rkt" "../rally/element.rkt" "../rally/door.rkt" "../rally/door-tools.rkt" (only-in "../rally/door-client.rkt" door-directory) "words.rkt" "private/parts.rkt" "private/asked-switch.rkt" "private/door-powers.rkt")
(provide
 (contract-out
  [make-door-control (->* (string? (-> (listof window?))) (#:directory (or/c #f path-string?) #:operations (listof door-operation?) #:without (listof string?)) door-control?)]
  [door-control? (-> any/c boolean?)]
  [door-control-open? (-> door-control? signal?)]
  [door-control-clients (-> door-control? signal?)]
  [door-control-close! (-> door-control? void?)]
  [door-switch (-> door-control? element?)]
  [door-sign (-> door-control? element?)]))

;; door: a signal of the open one, or #f
(struct door-control (name windows directory operations without door open? clients))
(define (make-door-control name windows #:directory [directory #f] #:operations [operations '()] #:without [without '()])
  (define door (signal #f))
  (door-control name windows directory operations without door
                (computed (lambda () (and (signal-ref door) #t)))
                (computed (lambda () (define d (signal-ref door)) (if d (signal-ref (door-clients d)) '())))))

(define (open! c)
  (define name (door-control-name c))
  (define-values (presses? _acts? asks? _gives?) (powers c))
  (define more? (or presses? (door-needs-more? (door-control-operations c))))      ; whether there is more to let a client in for than to read
  ;; what the first button lets it in for: the most that anything here needs
  (define all (if (or presses? (memq 'act (map (lambda (o) (door-tool-needs (door-operation-tool o))) (door-control-operations c)))) 'act 'ask))
  (define middle? (and asks? (eq? all 'act)))      ; whether to let it ask, and do no more, is a choice of its own
  (define (ask-person who answer gone?)
    ;; an alert has three buttons at the most: where a client can ask, that takes the place of reading only, since each question is answered anyway
    (define choices
      (cond [(not more?) (list (cons (kit-word 'read-only) 'read) (cons (kit-word 'refuse) 'refuse))]
            [else (list (cons (kit-word 'allow) all)
                        (if middle? (cons (kit-word 'read-and-ask) 'ask) (cons (kit-word 'read-only) 'read))
                        (cons (kit-word 'refuse) 'refuse))]))
    (define detail
      (cond [(not more?) (kit-word 'let-in-detail-read name (power-words c))]
            [(and presses? (null? (door-control-operations c))) (kit-word 'let-in-detail name)]
            [else (kit-word 'let-in-detail-with name (power-words c) (if middle? (kit-word 'ask-lets) (kit-word 'read-lets)))]))
    (ask ((door-control-windows c)) (kit-word 'let-in who name) detail
         (map car choices) (sub1 (length choices))
         (lambda (n) (answer (if (and n (< n (length choices))) (cdr (list-ref choices n)) 'refuse)))
         #:until gone?))
  (unless (signal-peek (door-control-door c))
    (signal-set! (door-control-door c)
                 (open-door (door-control-windows c) #:name name #:ask ask-person #:directory (or (door-control-directory c) (door-directory))
                            #:operations (door-control-operations c) #:without (door-control-without c)))))
(define (powers c) (door-powers (door-control-operations c) (door-control-without c)))
(define (power-words c) (door-power-words (door-control-operations c) (door-control-without c)))

(define (door-control-close! c)
  (define d (signal-peek (door-control-door c)))
  (when d
    (signal-set! (door-control-door c) #f)
    (door-close! d)))

(define (door-switch c)
  (define name (door-control-name c))
  (asked-switch (kit-word 'let-programs name) (door-control-open? c) #:windows (door-control-windows c)
                #:message (kit-word 'let-programs-ask name) #:detail (let-values ([(presses? _acts? _asks? _gives?) (powers c)])
                            (if (and presses? (null? (door-control-operations c)))
                                (kit-word 'let-programs-detail name)
                                (kit-word 'let-programs-detail-with name (power-words c))))
                #:yes (kit-word 'turn-on) #:turn (lambda (on?) (if on? (open! c) (door-control-close! c)))))

(define (door-sign c)
  (define name (door-control-name c))
  (define said
    (computed (lambda ()
                (define in (signal-ref (door-control-clients c)))
                (if (null? in) (kit-word 'programs-may name) (kit-word 'programs-in name (string-join in ", "))))))
  (door-read-only
   (row #:gap 10 #:padding 8 #:align 'center #:live 'polite #:visible? (door-control-open? c)
        #:backdrop (ground #:fill 'surface #:line 'caution #:radius 'radius-md)
        (icon 'warning #:size #f #:name (kit-word 'caution) #:foreground 'caution)
        (text said #:grow 1 #:wrap? #t)
        (button (kit-word 'stop) #:action (lambda () (door-control-close! c))))))
