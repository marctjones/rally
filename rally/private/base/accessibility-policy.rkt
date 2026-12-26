#lang racket/base
;; What Rally tells a screen reader (layer 0; docs/DESIGN.md §7). One policy for every closed role, state and
;; action: whether it is told, and why a bridge passes it over. Each bridge then spells that in the OS API
;; (host/cocoa/ax-words.rkt, host/native/accesskit-words.rkt). A gap that is not told yet is written here once,
;; per bridge that still has it. Closing those gaps is later work (#299, #287, #108, #158).
;;
;;   (policy-told-states who)     the states this bridge tells
;;   (policy-told-actions who)    the actions this bridge tells
;;   (policy-passed-over who)     the states and actions it is not told of, each with why
;;   who is 'cocoa or 'accesskit
(require racket/list "accessibility-words.rkt")
(provide policy-told-states policy-told-actions policy-passed-over)

(define cocoa-passed-over
  (hasheq 'focused "macOS asks the window which element has the focus"
          'pressed "how it looks while the pointer is down"
          'busy "macOS has it for a web page's areas only"
          'invalid "the description says what is wrong"
          'collapsed "what is not expanded"
          'checkbox-role "a value of 0 says it"
          'multiselectable "not told yet (#299)"
          'collapse "a press does it"
          'select "a press does it"
          'close "not offered yet (#158)"
          'submit "Return does it"))

(define accesskit-passed-over
  (hasheq 'focused "the update names the node with the focus"
          'pressed "how it looks while the pointer is down"
          'has-popup "AccessKit's adapters pass none on; expanded and collapsed are told"
          'close "AccessKit has no such action (#158)"
          'submit "AccessKit has no such action; Return does it"))

(define (passed-over who)
  (case who
    [(cocoa) cocoa-passed-over]
    [(accesskit) accesskit-passed-over]
    [else (raise-argument-error 'policy-passed-over "'cocoa or 'accesskit" who)]))

(define (told words passed)
  (filter (lambda (w) (not (hash-has-key? passed w))) words))

(define (policy-told-states who) (told states (passed-over who)))
(define (policy-told-actions who) (told action-names (passed-over who)))
(define (policy-passed-over who) (passed-over who))
