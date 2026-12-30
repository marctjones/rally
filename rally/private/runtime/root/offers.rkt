#lang racket/base
;; The declared commands (tree/command.rkt) that apply somewhere: an element's #:commands hold for all that is shown in it, so those of
;; every element around the thing count, the nearest first (rally #653).
(require "../../tree/element.rkt" "../../tree/command.rkt" "../../tree/action.rkt" "../../mechanisms/input.rkt" "../../mechanisms/command-hints.rkt"
         (only-in "../../tree/keys.rkt" shortcut-pressed more-keys more-keys? current-keys-before) "objects.rkt" "state.rkt")
(provide commands-around thing-actions key-offer key-off-because press-offer)

(define (commands-of el) (if (element-enabled? el) (property el 'commands) '()))

;; What the menu of a thing offers, which el shows
(define (thing-actions r el thing)
  (for/list ([c (in-list (commands-around el))] #:when (command-fits? c thing)) (command-on c r el (list thing))))

;; The command of target's that a key runs, as an action, or #f; or more-keys, where the key begins the sequence of one. It works on the thing that the keyboard is on. Where that is none that
;; fits, a shortcut asks for one, but a key that is pressed alone, as Delete, is left to what else hears it.
(define (key-offer r target e)
  (and (key-event? e) (memq (key-event-type e) '(key-down key-sequence))
       (for/or ([heard (in-list (commands-of-key target e))])
         (define c (cdr heard))
         (cond
           [(more-keys? (car heard)) (and (command-ready? c #f target) more-keys)]
           [(not (command-on-things? c)) (and (command-ready? c #f target) (command-on c r target '()))]
           [else
            (define on (thing-for-key r target c e))
            (cond [on (define thing (shown-object-value on)) (and (command-ready? c thing target) (command-on c r target (list thing)))]
                  [(asks-by-key? e) (and (command-ready? c #f target) (command-on c r target '()))]
                  [else #f])]))))
;; Why the command that the key would run there is off, or #f
(define (key-off-because r target e)
  (for/or ([heard (in-list (commands-of-key target e))] #:unless (more-keys? (car heard)))
    (define c (cdr heard))
    (define on (and (command-on-things? c) (thing-for-key r target c e)))
    (and (or on (not (command-on-things? c)) (asks-by-key? e))
         (command-off-because c (and on (shown-object-value on)) target))))
(define (asks-by-key? e) (or (pair? (remq 'shift (key-event-mods e))) (pair? (current-keys-before))))
;; Those that hear the key, each after how: #t where it is a shortcut of it, or the last of a sequence that is; more-keys where it begins one, which goes first
(define (commands-of-key target e)
  (for*/list ([c (in-list (commands-of target))] [heard (in-value (heard-by c (key-event-key e) (key-event-mods e)))] #:when heard)
    (cons heard c)))
(define (heard-by c key mods)
  (for/fold ([heard #f]) ([k (in-list (action-keys-now c))] #:break (more-keys? heard)) (or (shortcut-pressed k key mods) heard)))
(define (thing-for-key r target c e)
  (define f (root-focused* r))
  ;; only what is in target: a key that an extension's code sends to an element of its own finds nothing of others
  (define on (and f (or (eq? f target) (memq target (element-ancestors f))) (object-focused f (lambda (v) (command-fits? c v)))))
  ;; on a name in a text that can be edited, a key pressed alone is the text's (rally #698)
  (and on (or (asks-by-key? e) (not (written-object? on))) on))
(define (root-focused* r) (still-in r (root-focus r)))

;; The command that a click runs on the thing, which el shows, as an action, or #f
(define (press-offer r el thing e)
  (define kind (case (pointer-event-clicks e) [(1) 'click] [(2) 'double-click] [else #f]))
  (for/or ([c (in-list (commands-around el))]
           #:when (and kind (command-press c) (press-is? (command-press c) kind (pointer-event-mods e)))
           #:when (and (command-fits? c thing) (command-ready? c thing el)))
    (command-on c r el (list thing))))
