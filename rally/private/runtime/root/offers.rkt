#lang racket/base
;; The declared commands (tree/command.rkt) that apply somewhere: an element's #:commands hold for all that is shown in it, so those of
;; every element around the thing count, the nearest first (rally #653).
(require "../../tree/element.rkt" "../../tree/command.rkt" "../../tree/action.rkt" "../../mechanisms/input.rkt" "../../mechanisms/command-hints.rkt"
         (only-in "../../tree/keys.rkt" key-lookup) "objects.rkt" "state.rkt")
(provide commands-around thing-actions key-offer key-off-because press-offer)

(define (commands-of el) (if (element-enabled? el) (property el 'commands) '()))

;; What the menu of a thing offers, which el shows
(define (thing-actions r el thing)
  (for/list ([c (in-list (commands-around el))] #:when (command-fits? c thing)) (command-on c r el (list thing))))

;; The command of target's that a key runs, as an action, or #f. It works on the thing that the keyboard is on. Where that is none that
;; fits, a shortcut asks for one, but a key that is pressed alone, as Delete, is left to what else hears it.
(define (key-offer r target e)
  (and (key-event? e) (eq? (key-event-type e) 'key-down)
       (for/or ([c (in-list (commands-of-key target e))])
         (cond
           [(not (command-on-things? c)) (and (command-ready? c #f target) (command-on c r target '()))]
           [else
            (define on (thing-for-key r target c))
            (cond [on (define thing (shown-object-value on)) (and (command-ready? c thing target) (command-on c r target (list thing)))]
                  [(pair? (remq 'shift (key-event-mods e))) (and (command-ready? c #f target) (command-on c r target '()))]
                  [else #f])]))))
;; Why the command that the key would run there is off, or #f
(define (key-off-because r target e)
  (for/or ([c (in-list (commands-of-key target e))])
    (define on (and (command-on-things? c) (thing-for-key r target c)))
    (and (or on (not (command-on-things? c)) (pair? (remq 'shift (key-event-mods e))))
         (command-off-because c (and on (shown-object-value on)) target))))
(define (commands-of-key target e)
  (for/list ([c (in-list (commands-of target))]
             #:when (for/or ([k (in-list (command-keys c))]) (key-lookup (hash k #t) (key-event-key e) (key-event-mods e))))
    c))
(define (thing-for-key r target c)
  (define f (root-focused* r))
  ;; only what is in target: a key that an extension's code sends to an element of its own finds nothing of others
  (and f (or (eq? f target) (memq target (element-ancestors f))) (object-focused f (lambda (v) (command-fits? c v)))))
(define (root-focused* r) (still-in r (root-focus r)))

;; The command that a click runs on the thing, which el shows, as an action, or #f
(define (press-offer r el thing e)
  (define kind (case (pointer-event-clicks e) [(1) 'click] [(2) 'double-click] [else #f]))
  (for/or ([c (in-list (commands-around el))]
           #:when (and kind (command-press c) (press-is? (command-press c) kind (pointer-event-mods e)))
           #:when (and (command-fits? c thing) (command-ready? c thing el)))
    (command-on c r el (list thing))))
