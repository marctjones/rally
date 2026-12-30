#lang racket/base
;; rally/objects, for a program (rally #647): what runtime/shown-objects.rkt and controls/ask-object.rkt do for a root, for a window, a
;; root, or an element, which stands for the window it is in. The other names of rally/objects come from where they are made.
(require "../base/contract.rkt" "../tree/action.rkt"
         (prefix-in r: "../runtime/shown-objects.rkt") (only-in "../runtime/shown-objects.rkt" shown-object?)
         (prefix-in r: "../controls/ask-object.rkt")
         (prefix-in r: (only-in "../controls/commands.rkt" command-action)) (prefix-in r: (only-in "../tree/command.rkt" command-run-on)) (only-in "../controls/commands.rkt" command? conversion?) "place.rkt")
(define accepts/c (procedure-arity-includes/c 1))    ; no wrapper: allow-asking-for! knows a test by eq?
(provide
 (contract-out
  [shown-objects (->* (place/c) (accepts/c) (listof shown-object?))]
  [shown-object-at (->* (place/c real? real?) (accepts/c) (or/c #f shown-object?))]
  [focused-object (->* (place/c) (accepts/c) (or/c #f shown-object?))]
  [ask-for-object! (->* (place/c accepts/c #:prompt string? #:on-answer (-> any/c any)) (#:conversions (listof conversion?) #:more (or/c #f action?)) void?)]
  [command-action (-> command? place/c action?)]
  [command-run-on (-> command? any/c list? any)]      ; any place: a framework has one of its own
  [asking-for-object? (-> place/c boolean?)]))

(define (any-object v) #t)
(define (shown-objects p [accepts? any-object]) (r:shown-objects (root-of 'shown-objects p) accepts?))
(define (shown-object-at p x y [accepts? any-object]) (r:shown-object-at (root-of 'shown-object-at p) x y accepts?))
(define (focused-object p [accepts? any-object]) (r:focused-object (root-of 'focused-object p) accepts?))
(define (ask-for-object! p accepts? #:prompt prompt #:on-answer on-answer #:conversions [conversions '()] #:more [more #f])
  (r:ask-for-object! (root-of 'ask-for-object! p) accepts? #:prompt prompt #:on-answer on-answer #:conversions conversions #:more more))
(define (command-action c p) (r:command-action c (lambda () (root-of 'command-action p))))
(define (command-run-on c p given) (r:command-run-on c p given))
(define (asking-for-object? p) (r:asking-for-object? (root-of 'asking-for-object? p)))
