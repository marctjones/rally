#lang racket/base
;; What an element's properties are, by the three sources and the context, and what follows from them: whether it is visible, enabled, in the flow,
;; can take the focus, and the states that its style goes by.
(require (only-in "../action.rkt" enabled-value? off-because?) "../property.rkt" "type.rkt" "node.rkt" "base.rkt" "slots.rkt")
(provide the-property property-source property slot-property check-slots! call-with-slot-checks (struct-out context) context-changed! context-name? element-shown? element-visible?
         element-in-flow? element-enabled? element-on-itself? element-off-because element-focusable? element-style-states)

;; ---- values -----------------------------------------------------------------------------------------

(define (the-property el name)
  (or (type-property (type-of el) name)
      (raise-arguments-error 'property (format "~a has no property ~a" (element-type-name (type-of el)) name))))
;; A property's value comes from the first of three sources: the argument (a constant, a signal's
;; value, or an element's own change to a property nobody bound), the element style (the theme's
;; rules for the element's type, states and style class), the default. Theme, direction and scale
;; are context instead: set on a subtree, read by its descendants.
(define (property-source el name)
  (define p (the-property el name))
  (define v (hash-ref (element-locals el) name none))
  (define styled (if (eq? v none) (hash-ref (element-style-map el) name none) none))
  (cond
    [(not (eq? v none)) (values v 'argument)]
    [(not (eq? styled none)) (values styled 'style)]
    [(property-spec-inherits? p)
     (define from-above (inherited el name))
     (if (eq? from-above none) (values (property-spec-default p) 'default) (values from-above 'context))]
    [else (values (property-spec-default p) 'default)]))
(define (inherited el name)
  (define c (element-context el))
  (define from-above (hash-ref (context-inherited c) name none))
  (cond
    [(not (eq? from-above none)) from-above]
    [(let ([host (element-host (context-top c))]) (and host (hash-ref ((tree-host-context host)) name #f)))]
    [else none]))
;; property-source's value alone, for which what the type says of the property is looked up only where neither el nor its style
;; gives it: a layout asks some ten of each element
(define (property el name)
  (define v (hash-ref (element-locals el) name none))
  (define styled (if (eq? v none) (hash-ref (element-style-map el) name none) v))
  (define value
    (cond
      [(not (eq? styled none)) styled]
      [else
       (define p (the-property el name))
       (define from-above (if (property-spec-inherits? p) (inherited el name) none))
       (if (eq? from-above none) (property-spec-default p) from-above)]))
  (when checking? (check-slot el name value))
  value)

;; ---- the same by the properties' numbers (slots.rkt, rally #797) -------------------------------------------------------------
;;
;; What `property` gives, read by number: what el was given, then its style, then for an inherited one the context, then the type's
;; default. The reads go over to it in rally #799; until then a check holds the two to each other.
(define (slot-property el name)
  (define c (element-type el))
  (define i (or (slot-index el name)
                (raise-arguments-error 'property (format "~a has no property ~a" (element-type-name c) name))))
  (define v (own-value-at el i))
  (define styled (if (eq? v none) (vector-ref (resolved-style-given (element-style el)) i) v))
  (cond
    [(not (eq? styled none)) styled]
    [else
     (define from-above (if (property-spec-inherits? (vector-ref (element-type-specs c) i)) (inherited el name) none))
     (if (eq? from-above none) (vector-ref (element-type-defaults c) i) from-above)]))
;; The check, for tests: every read of a property is compared with the read by number, and a difference is an error.
;; RALLY_CHECK_SLOTS=1 turns it on for a whole run. A variable and no parameter: every read of a property looks at it.
(define checking? (and (getenv "RALLY_CHECK_SLOTS") #t))
(define (check-slots! on?) (set! checking? (and on? #t)))
(define (call-with-slot-checks thunk)
  (define before checking?)
  (dynamic-wind (lambda () (set! checking? #t)) thunk (lambda () (set! checking? before))))
(define (check-slot el name value)
  ;; an element of a type that was defined again goes by its old numbers until it is brought up to date (marks.rkt's refresh-type!)
  (when (eq? (type-of el) (element-type el))
    (define by-number (slot-property el name))
    (unless (eqv? value by-number)
      (raise-arguments-error 'property "the read by number differs from the read by name (rally #797)"
                             "element" el "property" name "by name" value "by number" by-number))))

;; ---- context: what a subtree is under (rally #132) -------------------------------------------------
;;
;; The inherited properties (theme, direction, scale, live) and whether an element and all its
;; ancestors are enabled and visible depend on the path to the top. Each element caches the answer for
;; its path: what the elements from the top down to it set of the inherited properties, and the two
;; conjunctions. A cache is good while `epoch` is the one it was made in; anything that can change an
;; answer (an inherited property, enabled? or visible? set anywhere, by argument or by style; a
;; subtree moved) moves the epoch on, and each element's answer is then made again from its parent's
;; when it is next asked for. So a read is one comparison, and a frame after such a change does one
;; step per element it reads, not one walk to the top.
(struct context (epoch top enabled? visible? inherited))
(define epoch 0)
(define (context-changed!) (set! epoch (add1 epoch)))
(define (context-name? name) (or (memq name inherited-names) (memq name '(enabled? visible?))))

;; What el itself gives for name, by argument or by its style, or none.
(define (own-value el name)
  (define v (hash-ref (element-locals el) name none))
  (if (eq? v none) (hash-ref (element-style-map el) name none) v))
(define (own-flag el name)
  (define v (own-value el name))
  (enabled-value? (if (eq? v none) (property-spec-default (hash-ref (element-type-props base-type) name)) v)))

(define (element-context el)
  (define c (element-context-cache el))
  (cond
    [(and c (eqv? (context-epoch c) epoch)) c]
    [else
     (define parent (element-parent el))
     (define above (and parent (element-context parent)))
     (define new
       (context epoch
                (if above (context-top above) el)
                (and (own-flag el 'enabled?) (or (not above) (context-enabled? above)))
                (and (own-flag el 'visible?) (or (not above) (context-visible? above)))
                (for/fold ([h (if above (context-inherited above) (hasheq))]) ([name (in-list inherited-names)])
                  (define v (own-value el name))
                  (if (eq? v none) h (hash-set h name v)))))
     (set-element-context-cache! el new)
     new]))
;; Visible, with every ancestor.
(define (element-shown? el) (context-visible? (element-context el)))

(define (element-visible? el) (and (property el 'visible?) #t))
;; Whether a panel lays el out among its children: a popup (an #:out-of-flow? type) is
;; laid out at no size and shown above the tree instead.
(define (element-in-flow? el)
  (and (element-visible? el) (not (element-type-out-of-flow? (type-of el)))))
;; Enabled, and visible, with every ancestor: from the element's context, so neither walks.
(define (element-enabled? el) (context-enabled? (element-context el)))
;; By its own #:enabled? alone, whatever it is in
(define (element-on-itself? el) (own-flag el 'enabled?))
;; Why el is off, in the program's words, or #f. Of what it is in and is off, the outermost says it: that would keep el off, whatever
;; else is changed.
(define (element-off-because el)
  (and (not (element-enabled? el))
       (let up ([a el] [why #f])
         (cond [(not a) why]
               [(own-flag a 'enabled?) (up (element-parent a) why)]
               [else (define v (own-value a 'enabled?)) (up (element-parent a) (and (off-because? v) v))]))))
;; One that is off is a stop of the keyboard where it says why by itself: it hears no key, and the root shows the reason (root/off.rkt).
(define (element-focusable? el)
  (define f (element-type-focusable? (type-of el)))
  (and (if (procedure? f) (call-hook el event focusable? element-type-focusable? #f) f)
       (let ([c (element-context el)])
         (and (context-visible? c)
              (or (context-enabled? c)
                  (and (off-because? (own-value el 'enabled?))
                       (let ([above (element-parent el)]) (or (not above) (element-enabled? above)))))))))

;; The states a element style's rules see: the element's own (hover, pressed, focused, ...), the
;; type's (a checkbox adds checked), and disabled when it or an ancestor is not enabled.
(define (element-style-states el)
  (append (element-states el) (call-hook el paint states element-type-states '())
          (if (element-enabled? el) '() '(disabled))))
