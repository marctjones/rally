#lang racket/base
;; rally/objects, for a program (rally #647): what runtime/shown-objects.rkt and controls/ask-object.rkt do for a root, for a window, a
;; root, or an element, which stands for the window it is in.
(require "../base/contract.rkt" (only-in "../tree/element.rkt" element?) "../tree/action.rkt"
         (only-in "../runtime/root.rkt" root?) (only-in "../runtime/element-services.rkt" element-root-of)
         (prefix-in r: "../runtime/shown-objects.rkt") (only-in "../runtime/shown-objects.rkt" shown-object? shown-object-value shown-object-name shown-object-bounds)
         (prefix-in r: "../controls/ask-object.rkt") (only-in "../controls/ask-object.rkt" allow-asking-for!)
         (prefix-in r: (only-in "../controls/commands.rkt" command-action)) (only-in "../controls/commands.rkt" command command? command-id command-title need need? conversion conversion?) (only-in "window.rkt" window? window-root))
(define place/c (or/c window? root? element?))
(define accepts/c (procedure-arity-includes/c 1))    ; no wrapper: allow-asking-for! knows a test by eq?
(provide
 allow-asking-for! command command? command-id command-title need need? conversion conversion? shown-object? shown-object-value shown-object-name shown-object-bounds
 (contract-out
  [shown-objects (->* (place/c) (accepts/c) (listof shown-object?))]
  [shown-object-at (->* (place/c real? real?) (accepts/c) (or/c #f shown-object?))]
  [focused-object (->* (place/c) (accepts/c) (or/c #f shown-object?))]
  [ask-for-object! (->* (place/c accepts/c #:prompt string? #:on-answer (-> any/c any)) (#:conversions (listof conversion?) #:more (or/c #f action?)) void?)]
  [command-action (-> command? place/c action?)]
  [asking-for-object? (-> place/c boolean?)]))

(define (root-of who p)
  (cond [(window? p) (window-root p)]
        [(root? p) p]
        [(element-root-of p)]
        [else (raise-arguments-error who "the element is in no window" "element" p)]))
(define (any-object v) #t)
(define (shown-objects p [accepts? any-object]) (r:shown-objects (root-of 'shown-objects p) accepts?))
(define (shown-object-at p x y [accepts? any-object]) (r:shown-object-at (root-of 'shown-object-at p) x y accepts?))
(define (focused-object p [accepts? any-object]) (r:focused-object (root-of 'focused-object p) accepts?))
(define (ask-for-object! p accepts? #:prompt prompt #:on-answer on-answer #:conversions [conversions '()] #:more [more #f])
  (r:ask-for-object! (root-of 'ask-for-object! p) accepts? #:prompt prompt #:on-answer on-answer #:conversions conversions #:more more))
(define (command-action c p) (r:command-action c (lambda () (root-of 'command-action p))))
(define (asking-for-object? p) (r:asking-for-object? (root-of 'asking-for-object? p)))
