#lang racket/base
;; Elements (layer 1; docs/DESIGN.md §4): the public module. define-element declares an element type,
;; and the rest reads an element and lets its type's hooks change it. tree/element.rkt holds the
;; whole of it, with the machinery only Rally's layout, style and frame use.
;;
;; An application mostly needs none of this: it makes elements with their constructors and gives
;; them signals and actions. An element's author needs it: a hook gets the element, reads its
;; properties, keeps its state in element-data, and says what changed with invalidate!.
(require "../base/contract.rkt" (only-in "action.rkt" off-because?) (except-in "element.rkt" define-element) (rename-in (only-in "element.rkt" define-element) [define-element own:define-element]) "constructor.rkt" "property.rkt" "../base/geom.rkt" "signal.rkt" "owner.rkt")
;; As element.rkt's, for a type that is not Rally's own: its hooks go through the invoker.
(define-syntax-rule (define-element name option ...) (own:define-element name #:outside? #t option ...))
(define kind/c (or/c 'measure 'arrange 'paint 'accessibility 'style))
(provide
 define-element properties define-properties takes/c
 (contract-out
  ;; element types
  [element-types (-> (listof element-type?))]
  [element-type? (-> any/c boolean?)]
  [element-type (-> element? element-type?)]
  [element-type-name (-> element-type? symbol?)]
  [element-type-source (-> element-type? any/c)]
  [element-type-properties (-> element-type? (listof symbol?))]
  [element-type-has-semantics? (-> element-type? boolean?)]
  [element-type-has-rows? (-> element-type? boolean?)]
  [struct focus-in ([element element?])]
  ;; constructors: what an element's or a control's procedure takes
  [constructor? (-> any/c boolean?)]
  [constructor-properties (-> constructor? (listof property-spec?))]
  [constructor-own-properties (-> constructor? (listof property-spec?))]
  ;; elements and the tree
  [element? (-> any/c boolean?)]
  [element-id (-> element? exact-positive-integer?)]
  [element-key (-> element? any/c)]
  [element-data (-> element? (and/c hash? (not/c immutable?)))]
  ;; the name of the control that it is, where define-control made it
  [element-control (-> element? (or/c #f symbol?))]
  [element-owner (-> element? (or/c #f owner?))]
  [element-parent (-> element? (or/c #f element?))]
  [element-children (-> element? (listof element?))]
  [element-ancestors (-> element? (listof element?))]
  [element-descendants (-> element? (listof element?))]
  [element-root (-> element? element?)]
  [append-child! (-> element? element? any)]
  [insert-child! (-> element? element? exact-nonnegative-integer? any)]
  [remove-child! (-> element? element? any)]
  ;; child, new container, and its place there, counted without it; without one, the last (rally #1015)
  [move-child! (->* (element? element?) (exact-nonnegative-integer?) any)]
  [set-children! (-> element? (listof element?) any)]
  ;; threads and subscriptions that live while it is in a root
  [while-attached! (->* (element? (-> any)) (#:each-root? any/c) element?)]
  ;; what an element is made from, as a value; rebuilding one from new inputs
  [inputs (unconstrained-domain-> inputs?)]
  [inputs? (-> any/c boolean?)]
  [inputs-type (-> inputs? element-type?)]
  [inputs-key (-> inputs? any/c)]
  [inputs-with-key (-> inputs? any/c inputs?)]
  [inputs-arguments (-> inputs? (and/c hash? immutable?))]
  [inputs-children (-> inputs? (listof (or/c inputs? element?)))]
  [same-inputs? (-> inputs? inputs? boolean?)]
  [inputs->element (-> inputs? element?)]
  [update-element! (-> element? inputs? element?)]
  [element-inputs (-> element? (or/c #f inputs?))]
  ;; where it is, after layout
  [element-size (-> element? size?)]
  [element-bounds (-> element? rect?)]
  [element-absolute-bounds (-> element? rect?)]
  ;; properties
  [property (-> element? symbol? any/c)]
  [property-source (-> element? symbol? (values any/c (or/c 'argument 'style 'context 'default)))]
  [set-property! (-> element? symbol? any/c any)]
  [clear-property! (-> element? symbol? any)]
  [set-uncontrolled! (-> element? symbol? any/c any)]
  [element-binding (-> element? symbol? (or/c #f signal?))]
  [check-bound-values? (parameter/c any/c)]
  [run-callback! (->* (element? symbol?) #:rest list? void?)]
  ;; states and change
  [element-visible? (-> element? boolean?)]
  [element-enabled? (-> element? boolean?)]
  [element-off-because (-> element? (or/c #f off-because?))]
  [element-focusable? (-> element? any/c)]
  [has-state? (-> element? symbol? boolean?)]
  [add-state! (-> element? symbol? any)]
  [remove-state! (-> element? symbol? any)]
  [set-state! (-> element? symbol? any/c any)]
  [claim-press! (-> element? void?)]
  [invalidate! (-> element? (listof kind/c) any)]))

;; What a tool can ask of a type: its properties' names, sorted, and which hooks it gives.
(define (element-type-properties t) (sort (hash-keys (element-type-props t)) symbol<?))
(define (element-type-has-semantics? t) (and (element-type-semantics t) #t))
(define (element-type-has-rows? t) (and (element-type-rows t) #t))
