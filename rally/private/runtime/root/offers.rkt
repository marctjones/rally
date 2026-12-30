#lang racket/base
;; The declared commands (tree/command.rkt) that apply somewhere: an element's #:commands hold for all that is shown in it, so those of
;; every element around the thing count, the nearest first (rally #653).
(require "../../tree/element.rkt" "../../tree/command.rkt" "../../tree/action.rkt" "../../mechanisms/input.rkt" "../../mechanisms/command-hints.rkt"
         (only-in "../../tree/keys.rkt" shortcut-pressed more-keys more-keys? current-keys-before) "objects.rkt" "state.rkt")
(provide commands-around thing-actions key-offer press-offer)

(define (commands-of el) (if (element-enabled? el) (property el 'commands) '()))

;; What the menu of a thing offers, which el shows
(define (thing-actions r el thing)
  (for/list ([c (in-list (commands-around el))] #:when (command-fits? c thing)) (command-on c r (list thing))))

;; The command of target's that a key runs, as an action, or #f; or more-keys, where the key begins the sequence of one. It works on the thing that the keyboard is on. Where that is none that
;; fits, a shortcut asks for one, but a key that is pressed alone, as Delete, is left to what else hears it.
(define (key-offer r target e)
  (and (key-event? e) (memq (key-event-type e) '(key-down key-sequence))
       (let ([mine (commands-of target)] [mods (key-event-mods e)])
         (and (pair? mine)
              (for*/or ([c (in-list mine)]
                        [heard (in-value (heard-by c (key-event-key e) mods))]
                        #:when heard
                        #:when (command-ready? c))
                (cond
                  [(more-keys? heard) more-keys]
                  [(not (command-on-things? c)) (command-on c r '())]
                  [else
                   (define f (root-focused* r))
                   ;; only what is in target: a key that an extension's code sends to an element of its own finds nothing of others
                   (define on (and f (or (eq? f target) (memq target (element-ancestors f))) (object-focused f (lambda (v) (command-fits? c v)))))
                   (cond [(and on (written-object? on) (null? (remq 'shift mods)) (null? (current-keys-before))) #f]
                         [on (command-on c r (list (shown-object-value on)))]
                         [(or (pair? (remq 'shift mods)) (pair? (current-keys-before))) (command-on c r '())]
                         [else #f])]))))))
;; #t where the key is one of c's shortcuts, or the last of a sequence that is; more-keys where it begins one, which goes first
(define (heard-by c key mods)
  (for/fold ([heard #f]) ([k (in-list (command-keys-now c))] #:break (more-keys? heard)) (or (shortcut-pressed k key mods) heard)))
(define (root-focused* r) (still-in r (root-focus r)))

;; The command that a click runs on the thing, which el shows, as an action, or #f
(define (press-offer r el thing e)
  (define kind (case (pointer-event-clicks e) [(1) 'click] [(2) 'double-click] [else #f]))
  (for/or ([c (in-list (commands-around el))]
           #:when (and kind (command-press c) (press-is? (command-press c) kind (pointer-event-mods e)))
           #:when (and (command-ready? c) (command-fits? c thing)))
    (command-on c r (list thing))))
