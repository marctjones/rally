#lang racket/base
;; What Rally tells a screen reader (layer 0; docs/DESIGN.md §7). One policy for every closed role, state and
;; action: whether it is told, and why a bridge passes it over. Each bridge then spells that in the OS API
;; (host/cocoa/ax-words.rkt, host/native/accesskit-words.rkt). A gap that a bridge still has is written here once.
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
          'collapse "a press does it"
          'select "a press does it"
          'submit "Return does it"
          'set-scroll-offset "a client sets the scroll bar's value"
          'realize-row "macOS has no such request; the rows beside those in view have nodes, and scroll into view"))

(define accesskit-passed-over
  (hasheq 'focused "the update names the node with the focus"
          'pressed "how it looks while the pointer is down"
          'has-popup "AccessKit's adapters pass none on; expanded and collapsed are told"
          'submit "AccessKit has no such action; Return does it"
          'realize-row "AccessKit has no such action; the rows beside those in view have nodes, and scroll into view"))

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
