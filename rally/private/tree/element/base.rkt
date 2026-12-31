#lang racket/base
;; Lists of properties, the ones that every element has, and an element type made of a list and hooks over those.
(require (only-in "../../base/site.rkt" placed) racket/contract/base (for-syntax racket/base "../../base/option-names.rkt") "../property.rkt" "../../base/geom.rkt" "../../base/cursor.rkt"
         (only-in "../drag.rkt" drag? drop-target?) (only-in "../../drawing/theme.rkt" theme?) (only-in "../../drawing/effect.rkt" filter-value?)
         (only-in "../../drawing/paint.rkt" shadow?) (only-in "../keys.rkt" shortcut/c) (only-in "../command.rkt" command?) (only-in "../action.rkt" enabled/c) "../semantics.rkt" (only-in "../../base/accessibility-words.rkt" roles)
         "type.rkt" "node.rkt")
(provide properties define-properties (for-syntax option-names) size/c base-properties inherited-names context-names base-type base-count make-element-type)

;; (properties [name default affect ... option ...] ...): a list of properties. An affect is measure,
;; arrange, paint, accessibility or style; the options are #:inherits (it inherits), #:contract c (a flat
;; contract on its values, checked by constructors) and #:incomparable (two values cannot be compared,
;; as a painter's cannot, so a new one always counts as changed) and #:required (a constructor must be given it).
;; Two more say what a view described as data has of it (property.rkt's described): #:undescribed, nothing; and #:event value or
;; #:event (value property), that the callback is an event, what the event carries, and which property the person changed with it.
(define-syntax (properties stx)
  (syntax-case stx ()
    [(_ clause ...)
     #`(list
        #,@(for/list ([c (in-list (syntax->list #'(clause ...)))])
             (syntax-case c ()
               [(name default rest ...)
                (let loop ([rest (syntax->list #'(rest ...))] [affects '()] [inherits? #f] [contract #'any/c] [comparable? #t] [required? #f] [described #''data])
                  (cond
                    [(null? rest)
                     #`(make-property-spec 'name default #:inherits? #,inherits?
                                  #:affects '#,(if (null? affects) '(paint) (reverse affects))
                                  #:contract #,contract #:comparable? #,comparable?
                                  #:required? #,required? #:default-source 'default #:described #,described)]
                    [(eq? (syntax-e (car rest)) '#:inherits) (loop (cdr rest) affects #t contract comparable? required? described)]
                    [(eq? (syntax-e (car rest)) '#:incomparable) (loop (cdr rest) affects inherits? contract #f required? described)]
                    [(eq? (syntax-e (car rest)) '#:required) (loop (cdr rest) affects inherits? contract comparable? #t described)]
                    [(eq? (syntax-e (car rest)) '#:undescribed) (loop (cdr rest) affects inherits? contract comparable? required? #''no)]
                    [(and (eq? (syntax-e (car rest)) '#:event) (pair? (cdr rest)))
                     (loop (cddr rest) affects inherits? contract comparable? required?
                           (syntax-case (cadr rest) (lambda)
                             [(lambda . _) #`(event-form #,(cadr rest) #f)]
                             [(value property) #'(event-form value 'property)]
                             [value #'(event-form value #f)]))]
                    [(and (eq? (syntax-e (car rest)) '#:contract) (pair? (cdr rest)))
                     (loop (cddr rest) affects inherits? (cadr rest) comparable? required? described)]
                    [(identifier? (car rest)) (loop (cdr rest) (cons (syntax-e (car rest)) affects) inherits? contract comparable? required? described)]
                    [else (raise-syntax-error 'props "expected an affect, #:inherits, #:incomparable, #:required, #:contract, #:event or #:undescribed" c (car rest))]))])))]))

;; (define-properties id clause ...): such a list, whose names are known while a module compiles (option-names.rkt).
(define-syntax (define-properties stx)
  (syntax-case stx ()
    [(_ id clause ...)
     (with-syntax ([names (option-names #'(properties clause ...))])
       #'(begin
           (define the-list (properties clause ...))
           (define-syntax id (known-options #'the-list 'names))))]))
(begin-for-syntax
  ;; The names in an expression for a list of properties, or #f when it does not show them.
  (define (option-names stx)
    (syntax-case stx (properties append type-properties quote)
      [(properties [name . _] ...) (map syntax-e (syntax->list #'(name ...)))]
      [(append list ...)
       (let ([each (map option-names (syntax->list #'(list ...)))])
         (and (andmap values each) (apply append each)))]
      [(type-properties type) (option-names #'type)]
      [(quote ()) '()]
      [id (identifier? #'id) (known-names #'id)]
      [_ #f])))

;; Contracts the properties share.
(define size/c (or/c #f (>=/c 0)))

;; Every element's properties.
(define-properties base-properties
         [visible? #t measure paint accessibility #:contract boolean?]
         ;; #f, or an off-because, which says why (tree/action.rkt, rally #697)
         [enabled? #t paint accessibility style #:contract enabled/c]
         [width #f measure #:contract size/c] [height #f measure #:contract size/c]
         [min-width 0 measure #:contract (>=/c 0)] [min-height 0 measure #:contract (>=/c 0)]
         [max-width +inf.0 measure #:contract (>=/c 0)] [max-height +inf.0 measure #:contract (>=/c 0)]
         [style-class #f style #:contract (or/c #f symbol?)]
         [theme #f #:inherits style paint measure #:undescribed #:contract (or/c #f theme? (takes/c (-> theme?)))]
         [direction 'ltr #:inherits measure paint accessibility #:contract (or/c 'ltr 'rtl)]
         [scale 1 #:inherits measure #:undescribed #:contract (>/c 0)]
         ;; attached: read by the parent
         [grow 0 measure #:contract (>=/c 0)] [align-self #f measure #:contract (or/c #f 'start 'center 'end 'stretch)]
         [grid-row 0 measure #:contract exact-nonnegative-integer?]
         [grid-column 0 measure #:contract exact-nonnegative-integer?]
         [row-span 1 measure #:contract exact-positive-integer?]
         [column-span 1 measure #:contract exact-positive-integer?]
         ;; on paper: the element is the first on a page (paginate, rally #637). It changes nothing in a window
         [page-break-before? #f #:contract boolean?]
         ;; keys: key bindings in this subtree, a hash from a key (a char or a symbol, or a list of
         ;; modifiers ending in one: '(shift tab), keys.rkt) to an action (or a plain thunk). A key the focused
         ;; element does not use goes up its ancestors, and the nearest binding that is enabled runs.
         [keys (hash) #:contract (hash/c shortcut/c (takes/c (-> any)) #:flat? #t)]
         ;; a string shown after the pointer rests on the element; the element's context menu: a list
         ;; of actions and separators, or a thunk that gives such a list, a menu element or #f. The procedure
         ;; may take the element, so that one serves many
         [tooltip #f #:contract (or/c #f string?)]
         [context-menu #f #:undescribed #:contract (or/c #f list? (takes/c (-> (or/c #f list? element?))) (takes/c (-> element? (or/c #f list? element?))))]
         ;; the pointer's shape over the element and what is in it, or (x y -> shape or #f) for one that differs
         ;; from place to place; #f: the type's own, or the container's
         [cursor #f paint #:contract (or/c #f cursor/c (takes/c (-> real? real? (or/c #f cursor/c))))]
         ;; drag and drop (drag.rkt): (x y -> drag or #f), asked when a left press there begins to move; and what may be
         ;; dropped on the element or on what is in it
         [drag #f #:contract (or/c #f (takes/c (-> real? real? (or/c #f drag?))))]
         [drop #f #:undescribed #:contract (or/c #f drop-target?)]
         ;; what assistive technology, Find and tests are told, beyond the type's own semantics: a
         ;; name; the elements (or their #:key) that label and describe it; whether changes in the
         ;; subtree are announced; the value it stands for, opaque to Rally
         [name #f accessibility #:contract (or/c #f string?)]
         [labelled-by '() accessibility #:contract list?] [described-by '() accessibility #:contract list?]
         [live #f #:inherits accessibility #:contract live/c]
         [presents #f accessibility]
         ;; (value) -> the entries that come first in the context menu of such a thing, shown by the element or one in it, or #f
         [object-menu #f #:undescribed #:contract (or/c #f (takes/c (-> any/c (or/c #f list?))))]
         ;; what can be done with the things that the element, and what is in it, shows (tree/command.rkt): in their menus, by keys and by clicks
         [commands '() accessibility #:undescribed #:contract (listof command?)]
         ;; what the element shows of the program's own things, for a text or a canvas: (el) -> a list of object-marks (tree/semantics.rkt)
         [objects #f accessibility #:undescribed #:contract (or/c #f (takes/c (-> element? list?)))]
         ;; what to find in the texts that the element is or holds: a list of recognizers (tree/semantics.rkt), which hold in place of those
         ;; of an element around it; '() for none; #f: those around it
         [recognizers #f accessibility #:undescribed #:contract (or/c #f (listof recognizer?))]
         ;; control: the element style that styles the element, when not its type's (a button
         ;; that is a button is styled by 'button); look-from: draw with the parent's look, all of it
         ;; ('parent) or one part (a checkbox's mark draws the checkbox's 'box part), so content
         ;; follows the state of the control it is in
         [style #f style paint #:undescribed #:contract (or/c #f symbol?)]
         [look-from #f style paint #:undescribed #:contract (or/c #f symbol?)]
         ;; role: the accessibility role, when not its type's
         [role #f accessibility #:contract (or/c #f role/c)]
         ;; a panel that shows part of its children (a scroll view) clips them to its bounds
         [clip-children? #f paint #:undescribed #:contract boolean?]
         ;; opacity: of the element and all in it, as one picture. shadow: what the element throws on what is behind
         ;; it, outside its bounds too: a shadow, a list of them, the name of one in the theme, or #f. It follows the
         ;; type's outline, with corners of shadow-radius, a number or a metric's name; #f: the element's own radius
         [opacity 1 paint #:contract (real-in 0 1)]
         [shadow #f paint #:contract (or/c #f symbol? shadow? (listof shadow?))]
         [shadow-radius #f paint #:contract (or/c #f symbol? (>=/c 0))]
         ;; effects: filters (effect.rkt) on the picture of the element and all in it, or the theme's name for some
         [effects #f paint #:contract (or/c #f symbol? (listof filter-value?))]
         ;; backdrop: (el g w h -> any), drawn under the element's own paint and its children (a
         ;; toolbar's band, drawn from its element style by a control function)
         [backdrop #f paint #:incomparable #:contract (or/c #f (takes/c (-> element? gfx? real? real? any)))]
         ;; roving: a group that is one stop in the Tab order. Tab enters it at the descendant last
         ;; focused (the first at the start); the arrow keys along its axis, Home and End move among
         ;; its focusable descendants, wrapping (the WAI-ARIA roving tab index)
         [roving #f #:contract (or/c #f 'horizontal 'vertical)])

;; The inherited properties, which every element has, and all the names an element's context holds.
(define inherited-names
  (for/list ([p (in-list base-properties)] #:when (property-spec-inherits? p)) (property-spec-name p)))
(define context-names (append '(enabled? visible?) inherited-names))

(define (default-intrinsic el) (size 0 0))
(define (default-layout el c)
  ;; a leaf: its natural size pulled inside the constraints
  (constraints-clamp c ((element-type-intrinsic (type-of el)) el)))
;; ---- the properties' numbers (type.rkt, rally #797) ----------------------------------------------------------------------
;; Every element's properties, each with its number: its place in base-properties.
(define base-specs (for/list ([p (in-list base-properties)] [i (in-naturals)]) (property-spec-at p i)))
(define base-count (length base-specs))
(define base-props (for/hasheq ([p (in-list base-specs)]) (values (property-spec-name p) p)))
;; A type's properties by name and by number, and their defaults by number, of the type's own list. One of its own that has the name
;; of one that every element has takes that one's number, and stands in its place.
(define (number-properties who own)
  (define-values (props count)
    (for/fold ([props base-props] [count base-count]) ([p (in-list own)])
      (define before (hash-ref props (property-spec-name p) #f))
      (if before
          (values (hash-set props (property-spec-name p) (property-spec-at p (property-spec-index before))) count)
          (values (hash-set props (property-spec-name p) (property-spec-at p count)) (add1 count)))))
  (when (> count slot-limit)
    (placed (raise-arguments-error who (format "an element type has at most ~a properties, with the ~a that every element has" slot-limit base-count)
                                   "properties" count)))
  (define specs (make-vector count #f))
  (for ([p (in-hash-values props)]) (vector-set! specs (property-spec-index p) p))
  (values props (vector->immutable-vector specs)
          (vector->immutable-vector (for/vector #:length count ([p (in-vector specs)]) (property-spec-default p)))))

(define base-type
  (let-values ([(props specs defaults) (number-properties 'element '())])
    (element-type** #:name 'element #:source #f #:props props #:specs specs #:defaults defaults #:content #f
                    #:intrinsic default-intrinsic #:layout default-layout #:paint (lambda (el g w h) (void)) #:hit (lambda (el x y) #t)
                    #:on-event (lambda (el ev) #f) #:focusable? #f #:states (lambda (el) '()) #:role 'generic-container #:semantics #f
                    #:merge-children? #f #:exclude-children? #f #:rows #f #:row-texts #f #:active-row #f #:out-of-flow? #f
                    #:relayout-boundary? #f #:repaint-boundary? #f #:child-boundaries? #f #:damage-differences? #f
                    #:edits (lambda (el) (hasheq)) #:cursor (lambda (el x y) #f) #:drag (lambda (el x y) #f) #:drop (lambda (el) #f)
                    #:min-content (lambda (el) #f) #:paint-over #f #:outline (lambda (el w h) (rect 0 0 w h)) #:overflow (lambda (el) 0)
                    #:pans (lambda (el) '()) #:keeps '() #:outside? #f)))

;; An element type: its own properties over the base properties every element has, and its hooks,
;; each defaulting to the base's. Element types do not inherit from one another: behaviour two types
;; share is an ordinary function both call.
(define (make-element-type name #:source [source #f] #:properties [ps '()] #:content [content #f]
                           #:intrinsic [intrinsic #f] #:layout [layout #f] #:paint [paint #f] #:hit [hit #f]
                           #:on-event [on-event #f] #:focusable? [focusable? #f] #:states [states #f]
                           #:role [role #f] #:semantics [semantics #f]
                           #:merge-children? [merge? #f] #:exclude-children? [exclude? #f]
                           #:rows [rows #f] #:row-texts [row-texts #f] #:active-row [active-row #f] #:out-of-flow? [out-of-flow? #f]
                           #:relayout-boundary? [relayout-boundary? #f] #:repaint-boundary? [repaint-boundary? #f]
                           #:child-boundaries? [child-boundaries? #f] #:damage-differences? [damage-differences? #f]
                           #:edits [edits #f] #:cursor [cursor #f] #:drag [drag #f] #:drop [drop #f]
                           #:min-content [min-content #f] #:paint-over [paint-over #f] #:outline [outline #f] #:overflow [overflow #f] #:pans [pans #f] #:keeps [keeps '()]
                           #:outside? [outside? #f])
  (define (hook who v arity)
    (unless (or (not v) (procedure-arity-includes? v arity))
      (placed (raise-argument-error name (format "a procedure of ~a argument~a for ~a" arity (if (= arity 1) "" "s") who) v))))
  (hook '#:intrinsic intrinsic 1) (hook '#:layout layout 2) (hook '#:paint paint 4) (hook '#:hit hit 3)
  (hook '#:on-event on-event 2) (hook '#:states states 1) (hook '#:semantics semantics 1)
  (hook '#:min-content min-content 1) (hook '#:edits edits 1) (hook '#:paint-over paint-over 4) (hook '#:outline outline 3) (hook '#:overflow overflow 1) (hook '#:pans pans 1) (hook '#:cursor cursor 3) (hook '#:drag drag 3) (hook '#:drop drop 1) (hook '#:rows rows 1) (hook '#:row-texts row-texts 2) (hook '#:active-row active-row 1)
  (when (procedure? focusable?) (hook '#:focusable? focusable? 1))
  (when (procedure? relayout-boundary?) (hook '#:relayout-boundary? relayout-boundary? 1))
  (unless (or (not role) (role/c role)) (placed (raise-argument-error name (format "one of ~a for #:role" roles) role)))
  (define base base-type)
  (define-values (props specs defaults) (number-properties name ps))
  (element-type** #:name name #:source source #:props props #:specs specs #:defaults defaults #:content content
                  #:intrinsic (or intrinsic (element-type-intrinsic base)) #:layout (or layout (element-type-layout base))
                  #:paint (or paint (element-type-paint base)) #:hit (or hit (element-type-hit base))
                  #:on-event (or on-event (element-type-on-event base))
                  #:focusable? focusable? #:states (or states (element-type-states base))
                  #:role (or role (element-type-role base)) #:semantics semantics #:merge-children? merge? #:exclude-children? exclude?
                  #:rows rows #:row-texts row-texts #:active-row active-row #:out-of-flow? out-of-flow?
                  #:relayout-boundary? (if (procedure? relayout-boundary?) relayout-boundary? (and relayout-boundary? #t))
                  #:repaint-boundary? (and repaint-boundary? #t) #:child-boundaries? (and child-boundaries? #t)
                  #:damage-differences? (and damage-differences? #t)
                  #:edits (or edits (element-type-edits base)) #:cursor (or cursor (element-type-cursor base))
                  #:drag (or drag (element-type-drag base)) #:drop (or drop (element-type-drop base))
                  #:min-content (or min-content (element-type-min-content base)) #:paint-over paint-over
                  #:outline (or outline (element-type-outline base)) #:overflow (or overflow (element-type-overflow base))
                  #:pans (or pans (element-type-pans base)) #:keeps keeps #:outside? (and outside? #t)))
