#lang racket/base
;; Elements, all of them (layer 1; docs/DESIGN.md §4): the retained tree and its machinery. Rally's own
;; modules require this one; applications and extensions require element.rkt, which provides the
;; public part under contract. An element is one struct plus an immutable per-type descriptor (an
;; element-type), declared with define-element. Dispatch is a field reference; the descriptor lists
;; its properties and hooks, so tools can enumerate them.
;;
;;   (define-element name option ...)      defines name-type, name? and the constructor `name`
;;     #:properties     (properties [name default affect ... maybe #:inherits] ...)
;;     #:content   the property a first positional argument sets: (button "OK")
;;     #:intrinsic (el -> size)         natural size, side-effect free (cached by the layout)
;;     #:min-content (el -> width or #f)  the narrowest it can be without cutting anything, when that is
;;                                      less than its natural width (a text that wraps); #f, the default, when not
;;     #:layout    (el constraints -> size)      size under constraints; a panel lays out and places its children
;;     #:paint     (el g w h -> any)    draws at the element's origin, under its theme. What it drew is kept and
;;                                      drawn again while the element is unchanged (root/paint.rkt's display
;;                                      lists): it runs again once the element is marked for paint, its
;;                                      layout runs, or an ancestor's painter runs
;;     #:hit       (el x y -> boolean)  whether a point (element coordinates) is the element's
;;     #:on-event  (el ev -> boolean)   the type's own handling of a routed event; #t stops it
;;     #:cursor    (el x y -> cursor/c or #f)   the pointer's shape at a point (element coordinates); #f, the
;;                                      default, leaves it to the container. A #:cursor property comes first
;;     #:drag      (el x y -> drag or #f)   what a press at a point drags, once it moves (drag.rkt). A #:drag property comes first
;;     #:drop      (el -> drop-target or #f)   what may be dropped on it. A #:drop property comes first
;;     #:edits     (el -> hasheq)       the editing commands (action.rkt's edit/c) it takes, each with whether there
;;                                      is anything for it to do now: menus show Copy enabled by it. Its #:on-event
;;                                      handles the edit-event of each
;;     #:focusable? boolean or (el -> boolean)
;;     #:states    (el -> list)         more states for style rules (a checkbox's 'checked)
;;     #:role      its accessibility role (AccessKit's vocabulary), a symbol
;;     #:semantics (el -> semantics)    what the element means (semantics.rkt); without it, its role
;;                                      alone. A type that shows text or rows must give one
;;     #:merge-children?    #t: its children are not nodes of their own; their names and actions
;;                                      fold into the element's (a button's label and icon)
;;     #:exclude-children?  #t: its children are not nodes at all (decoration)
;;     #:rows       (el -> list of vnode)  the rows in view of a virtualised view (accessibility.rkt)
;;     #:row-texts  (el which -> row-texts or #f)   the texts of its rows, those out of view too: 'all, or the 'chosen (row-texts.rkt)
;;     #:active-row (el -> key, focus-in or #f)   the row that has the focus when the element has it; (focus-in other),
;;                                      when the keys move a row of another element, that one's active row
;;     #:pans       (el -> list of 'x and 'y)   the ways a finger scrolls it now; the scroll comes as wheel-events
;;     #:out-of-flow? #t: a panel gives it no room; its content shows above the tree (a popup)
;;     #:relayout-boundary? #t: its size does not follow its content, so a size change below it is
;;                                      laid out from it and climbs no further (docs/DESIGN.md §6).
;;                                      Without it, an element laid out under tight constraints is one
;;     #:repaint-boundary?  #t: what it draws and its children are clipped to its bounds, whatever
;;                                      clip-children? says, so a paint change inside it damages nothing outside
;;                                      them: for an element that shows part of its content
;;     #:child-boundaries?  #t: it clips each child to that child's bounds (a split pane's panes)
;;     #:damage-differences? #t: marked for paint, it is repainted only where what it draws differs from
;;                                      what it drew last (docs/DESIGN.md §6 "Drawing"): for a painter that
;;                                      draws many parts, each in a clip of its own (a text's rows)
;;     #:paint-over (el g w h)         what it draws above its children, where #:paint is below them: a mark of where a
;;                                      drop would go, a ring. It runs when #:paint does
;;     #:outline   (el w h -> rect)     the box its look draws, inside its w x h bounds, which its shadow follows;
;;                                      without it, all of them. A button taller than its box gives the box
;;     #:overflow  (el -> px)           how far outside its bounds its painter draws, on every side, by its properties,
;;                                      states and style: damage and clips take that in, layout and hits do not
;;
;;     #:style-names (#:parts (knob) #:states (open) #:properties (needle))   what an element style for the type may name
;;                                      besides what every element has, for element-style's #:for (style.rkt). It is bound,
;;                                      as syntax, to name-style-names, which the module provides beside name. Also
;;                                      #:from other: all that the element style `other` may name
;;     #:keeps (key ...)    what of the person's own, kept in element-data under these keys (a caret, how far it is
;;                          scrolled), goes along when a view is made again from changed code (carry-state!)
;;
;; define-element also registers the type under its name and the module that defines it, replacing
;; an earlier definition: element-types lists them. While a program is being developed
;; (current-live-redefinition?, reload.rkt; rally #151), the earlier one points to the one that replaces it, and every element
;; made of it is of the new type from then on.
;;
;;   (name #:prop value ... child ...)  a new element; an unknown keyword is an error naming the
;;                                       closest property; #f children are dropped
;;   (inputs type #:prop value ... child ...)   what an element would be made from, as a value: an
;;                                       element's rebuild compares it with the last one (rally #146)
;;   property  property-source                     a value, and which of the three sources gave it
;;   set-property!  clear-property!                    for element authors: an element's own change
;;   watch-properties!                                 runs a procedure after a change of an element's own properties
;;   run-callback!                                     calls what a callback property holds, through the invoker
;;   element-children  append-child!  remove-child!  element-ancestors  element-root
;;   add-state!  remove-state!  has-state?               'hover 'pressed 'focused 'focus-visible 'disabled 'checked ...
;;   carry-state!  own-signal!                           the person's state, from an element to the one made in its place
;;   mark-control!  element-control  control?           what control an element is, where one made it
;;   while-attached!                                     threads and subscriptions that live while el is in a root
;;   invalidate!                                         flags: 'measure 'arrange 'paint 'accessibility 'style
;;
;; Each element has a process-unique id, also its accessibility node id, and a key for the view
;; layer's matching. The tree belongs to the interface thread.
(require racket/list racket/string racket/contract/base (for-syntax racket/base racket/list racket/syntax "../drawing/style-declaration.rkt" "../base/option-names.rkt")
         "property.rkt" "../base/geom.rkt" "../base/cursor.rkt" (only-in "drag.rkt" drag? drop-target?) (only-in "../drawing/theme.rkt" theme?) (only-in "../drawing/effect.rkt" filter-value?) (only-in "../drawing/paint.rkt" shadow?) "signal.rkt" "owner.rkt" "invoker.rkt" "action.rkt" (only-in "keys.rkt" key-spec/c) "semantics.rkt" "constructor.rkt" "../base/interface-thread.rkt" (only-in "../base/accessibility-words.rkt" roles))
(provide define-element properties define-properties define-constructor (struct-out element-type-struct) base-type element-types run-callback!
         current-live-redefinition? element-type-replaced? refresh-type! set-element-made-hook! carry-state! own-signal!
         element? element-id (rename-out [type-of element-type]) element-key set-element-key! element-parent element-children
         element-size element-bounds set-element-size! set-element-bounds! element-last-c set-element-last-c!
         element-intrinsic set-element-intrinsic! element-min-content set-element-min-content! element-flags element-data element-datum element-states
         element-style-map element-locals (rename-out [set-style-map! set-element-style-map!])
         element-host (rename-out [set-host! set-element-host!]) (struct-out tree-host) check-free!
         element-owner element-guarded? call-hook hook-failed hook-failed? element-within-reach? element-edge? mark-edge!
         while-attached! settle-life! link!
         type-property type-properties element-is?
         property property/name property-place property-at set-property! clear-property! property-source watch-properties!
         append-child! insert-child! remove-child! set-children! replace-children! element-ancestors element-root
         element-absolute-bounds element-descendants entries-within
         add-state! remove-state! has-state? set-state! claim-press!
         invalidate! invalidate-subtree! clear-flag! flag?
         element-painted set-element-painted! (struct-out painted) painted-ops mark-repaint! damage!
         element-boundary? set-element-boundary?! element-clips? element-clip-rect set-element-clip-rect! element-damage-bounds element-clip-bounds cut-by-ancestors element-shown?
         mark-control! element-control control?
         element-focusable? element-visible? element-enabled? element-style-states (struct-out focus-in)
         make-element bind-property! check-bound-values? element-binding set-uncontrolled! fresh-element-id
         size/c takes/c element-constructor-of element-in-flow?
         (rename-out [make-inputs inputs]) checked-inputs inputs? (rename-out [inputs-type-now inputs-type]) inputs-key inputs-arguments inputs-children
         inputs-with-key same-inputs? inputs->element update-element! update-arguments! element-inputs)

;; ---- classes --------------------------------------------------------------------------------------

(struct element-type (name source props content intrinsic layout paint hit on-event focusable? states
                      role semantics merge-children? exclude-children? rows row-texts active-row out-of-flow?
                      relayout-boundary? repaint-boundary? child-boundaries? damage-differences? edits cursor drag drop min-content paint-over outline overflow pans keeps
                      outside?   ; whether a program defines it, and not Rally: its hooks then go through the invoker (call-hook)
                      specs      ; property-spec by place, or #f where this type has none (rally #483)
                      [next #:auto #:mutable])   ; the type that replaced this one, or #f
  #:auto-value #f
  #:name element-type-struct #:constructor-name element-type*)

(struct focus-in (element))

;; What an element drew last, as the root keeps it (root/paint.rkt): the stamp of the run, and the operations
;; below its children and above them.
(struct painted (stamp under over))
(define (painted-ops p) (append (painted-under p) (painted-over p)))

(define (type-property c name) (hash-ref (element-type-props c) name #f))
(define (type-properties c) (hash-values (element-type-props c)))

;; Each property name has a place, the same on every type. A type keeps its specs in a vector by that
;; place, so a read whose name is known finds the spec with vector-ref. The hash stays, for a name known
;; only when the program runs, and for tools that list a type's properties.
(define property-indices (make-hasheq))
(define property-index-count 0)
(define (intern-property-name! name)
  (unless (hash-has-key? property-indices name)
    (hash-set! property-indices name property-index-count)
    (set! property-index-count (add1 property-index-count))))
(define (property-place name) (hash-ref property-indices name #f))
(define (props->specs props)
  (for ([name (in-hash-keys props)]) (intern-property-name! name))
  (define specs (make-vector property-index-count #f))
  (for ([(name p) (in-hash props)])
    (vector-set! specs (hash-ref property-indices name) p))
  specs)
(define (type-property-at c place)
  (define specs (element-type-specs c))
  (and (< place (vector-length specs)) (vector-ref specs place)))

;; The types defined in this process: (cons source name) -> element type, the latest definition of each.
(define registry (make-hash))
;; Whether a type that is defined again replaces the earlier one in the elements that are there. Two modules' test
;; cases may each define a type of one name, so only a program that is being developed says yes.
(define current-live-redefinition? (make-parameter #f (lambda (v) (and v #t))))
(define (register-element-type! t)
  (define key (cons (element-type-source t) (element-type-name t)))
  (define before (hash-ref registry key #f))
  (when (and before (current-live-redefinition?)) (set-element-type-next! before t))
  (hash-set! registry key t)
  t)
(define (latest t) (let ([n (element-type-next t)]) (if n (latest n) t)))
(define (element-type-replaced? t) (and (element-type-next t) #t))
(define (element-types) (hash-values registry))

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
         [enabled? #t paint accessibility style #:contract boolean?]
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
         ;; keys: key bindings in this subtree, a hash from a key (a char or a symbol, or a list of
         ;; modifiers ending in one: '(shift tab), keys.rkt) to an action (or a plain thunk). A key the focused
         ;; element does not use goes up its ancestors, and the nearest binding that is enabled runs.
         [keys (hash) #:contract (hash/c key-spec/c (takes/c (-> any)) #:flat? #t)]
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
(define base-props (for/hasheq ([p (in-list base-properties)]) (values (property-spec-name p) p)))
(define base-type
  (element-type* 'element #f base-props #f
          default-intrinsic default-layout (lambda (el g w h) (void)) (lambda (el x y) #t)
          (lambda (el ev) #f) #f (lambda (el) '()) 'generic-container #f #f #f #f #f #f #f #f #f #f #f (lambda (el) (hasheq)) (lambda (el x y) #f)
          (lambda (el x y) #f) (lambda (el) #f) (lambda (el) #f) #f (lambda (el w h) (rect 0 0 w h)) (lambda (el) 0) (lambda (el) '()) '() #f
          (props->specs base-props)))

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
      (raise-argument-error name (format "a procedure of ~a argument~a for ~a" arity (if (= arity 1) "" "s") who) v)))
  (hook '#:intrinsic intrinsic 1) (hook '#:layout layout 2) (hook '#:paint paint 4) (hook '#:hit hit 3)
  (hook '#:on-event on-event 2) (hook '#:states states 1) (hook '#:semantics semantics 1)
  (hook '#:min-content min-content 1) (hook '#:edits edits 1) (hook '#:paint-over paint-over 4) (hook '#:outline outline 3) (hook '#:overflow overflow 1) (hook '#:pans pans 1) (hook '#:cursor cursor 3) (hook '#:drag drag 3) (hook '#:drop drop 1) (hook '#:rows rows 1) (hook '#:row-texts row-texts 2) (hook '#:active-row active-row 1)
  (when (procedure? focusable?) (hook '#:focusable? focusable? 1))
  (unless (or (not role) (role/c role)) (raise-argument-error name (format "one of ~a for #:role" roles) role))
  (define base base-type)
  (define props (for/fold ([h (element-type-props base)]) ([p (in-list ps)]) (hash-set h (property-spec-name p) p)))
  (element-type* name source
                 props
                 content
                 (or intrinsic (element-type-intrinsic base)) (or layout (element-type-layout base))
                 (or paint (element-type-paint base)) (or hit (element-type-hit base))
                 (or on-event (element-type-on-event base))
                 focusable? (or states (element-type-states base))
                 (or role (element-type-role base)) semantics merge? exclude? rows row-texts active-row out-of-flow?
                 (and relayout-boundary? #t) (and repaint-boundary? #t) (and child-boundaries? #t) (and damage-differences? #t)
                 (or edits (element-type-edits base)) (or cursor (element-type-cursor base))
                 (or drag (element-type-drag base)) (or drop (element-type-drop base))
                 (or min-content (element-type-min-content base)) paint-over (or outline (element-type-outline base)) (or overflow (element-type-overflow base)) (or pans (element-type-pans base)) keeps (and outside? #t)
                 (props->specs props)))

(begin-for-syntax
  ;; define-element's options -> what follows #:style-names, or #f, and the other options
  (define (split-style-names options)
    (define after (memf (lambda (o) (eq? (syntax-e o) '#:style-names)) options))
    (cond [(and after (pair? (cdr after)))
           (define before (for/list ([o (in-list options)] #:break (eq? o (car after))) o))
           (list* (cadr after) (append before (cddr after)))]
          [else (cons #f options)]))
  ;; The names of all the properties of a type with these options, or #f.
  (define (type-option-names options)
    (define after (memf (lambda (o) (eq? (syntax-e o) '#:properties)) options))
    (define own (if (and after (pair? (cdr after))) (option-names (cadr after)) '()))
    (and own (remove-duplicates (append own (known-names #'base-properties))))))
;; Where its #:properties show their names, the constructor and the type are bound to what knows them: an option the type does
;; not have is then an error while the caller's module compiles, and a control made of the type knows what it takes (rally #346).
(define-syntax (define-element stx)
  (syntax-case stx ()
    [(_ name given ...)
     (with-syntax* ([cls (format-id #'name "~a-type" #'name)]
                    [pred (format-id #'name "~a?" #'name)]
                    [(names opt ...) (split-style-names (syntax->list #'(given ...)))]
                    [(declaration ...) (if (syntax-e #'names) (list (define-declaration #'name #'names stx)) '())]
                    [options (type-option-names (syntax->list #'(opt ...)))]
                    [(binding ...)
                     (if (syntax-e #'options)
                         #'((define-syntax cls (known-options #'the-type 'options))
                            (define-syntax name (known-constructor #'the-constructor 'options)))
                         #'((define cls the-type) (define name the-constructor)))])
       #'(begin
           declaration ...
           (define the-type
             (register-element-type!
              (make-element-type 'name #:source (variable-reference->module-source (#%variable-reference)) opt ...)))
           (define (pred v) (element-is? v the-type))
           (define the-constructor (element-constructor the-type))
           binding ...))]))
;; (define-constructor name type own '(hidden ...) constructor): name is this constructor, of elements of type or of what a control makes
;; of one, which takes the properties of own, and type's but the hidden ones. It checks its options as define-element's does.
(define-syntax (define-constructor stx)
  (syntax-case stx (quote)
    [(_ name type own (quote (hidden ...)) constructor)
     (let ([its (option-names #'own)] [others (known-names #'type)])
       (unless its (raise-syntax-error #f "the names of these properties are not known here; write (properties ...), or a list from define-properties" #'own))
       (unless others (raise-syntax-error #f "not an element type whose properties are known here" #'type))
       (with-syntax ([names (remove-duplicates (append its (remq* (map syntax-e (syntax->list #'(hidden ...))) others)))])
         #'(begin
             (define the-constructor constructor)
             (define-syntax name (known-constructor #'the-constructor 'names)))))]))

;; The narrowest width of each container that was asked (layout.rkt's min-content-width), until what
;; it holds may have changed. Beside the element and not in it: few are ever asked.
(define min-contents (make-weak-hasheq))
(define (element-min-content el [none 'unknown]) (hash-ref min-contents el none))
(define (set-element-min-content! el w) (hash-set! min-contents el w))
(define (forget-min-content! el) (hash-remove! min-contents el))

;; ---- elements -------------------------------------------------------------------------------------

(struct element (id [type #:mutable] [key #:mutable] [parent #:mutable] [kids #:mutable] [appended #:mutable]
                 ;; locals: the properties set on it, an immutable table: most elements set two or three
                 [locals #:mutable] [style-map #:mutable]
                 [states #:mutable] [flags #:mutable]
                 [size #:mutable] [bounds #:mutable] [last-c #:mutable] [intrinsic #:mutable]
                 ;; data*: #f until something is kept of the element (element-data)
                 ;; host: at the top of a tree that shows somewhere, what holds it (tree-host), else #f. owner: whose code made it (owner.rkt)
                 [host #:mutable] owner [data* #:mutable]
                 [context-cache #:mutable] [boundary? #:mutable]
                 ;; #f, or (cons stamp display-list): what its painter drew when it last ran (root.rkt)
                 [painted #:mutable]
                 ;; the controls it is, the outermost first: names (mark-control!)
                 [controls #:mutable])
  #:property prop:owned (cons (lambda (el) (element-owner el)) (lambda (el) (element-type-name (type-of el))))
  ;; #<button 17 "OK">: its type, its id, and its name or its content when that is text
  #:property prop:custom-write
  (lambda (el port mode)
    (define locals (element-locals el))
    (define content (element-type-content (type-of el)))
    (define label (or (hash-ref locals 'name #f) (and content (hash-ref locals content #f))))
    (fprintf port "#<~a ~a" (element-type-name (type-of el)) (element-id el))
    (when (string? label) (fprintf port " ~s" (if (> (string-length label) 40) (string-append (substring label 0 40) "...") label)))
    (write-string ">" port)))

;; What the top of a tree that shows somewhere has: procedures of the root that holds it (runtime/root/open.rkt), which hears what
;; changed and answers for the whole.
;;   (invalidated el kinds) (damaged el) (overflowed el) (leaving el) (subtree el kinds) (layout el) (life el) (claim-press el)
;;   (context) -> the inherited properties of the top   (fire el event within)   (shown-bounds el)   (root) -> the root
(struct tree-host (invalidated damaged overflowed leaving subtree layout context fire life claim-press shown-bounds root))

;; ---- hooks, and whose they are (rally #412, #461) ---------------------------------------------------------------------
;;
;; A hook of a type that a program defines, and any hook of an element that an owner's code made, is the application's code: it goes
;; through the invoker, told of the element and the hook, so one that raises, or that is ended, ends nothing else. A hook of Rally's own
;; types is called directly otherwise, which costs a frame nothing.
(define (element-guarded? el) (and (or (element-owner el) (element-type-outside? (type-of el))) #t))
(define hook-failed (string->uninterned-symbol "failed"))
(define (hook-failed? v) (eq? v hook-failed))
;; (call-hook el kind name accessor default arg ...)   what the hook gives; default, an expression, when it failed.
;; #:check says what a guarded one has to give.
(define-syntax call-hook
  (syntax-rules ()
    [(_ el kind name accessor default #:check ok? arg ...)
     (let* ([e el] [f (accessor (type-of e))])
       (if (element-guarded? e)
           (let ([v (invoke (lambda () (check-hook-result e 'name ok? (f e arg ...))) hook-failed 'kind 'name (element-owner e) e)])
             (if (hook-failed? v) default v))
           (f e arg ...)))]
    [(_ el kind name accessor default arg ...) (call-hook el kind name accessor default #:check values* arg ...)]))
(define (values* v) #t)
(define (check-hook-result el name ok? v)
  (unless (ok? v)
    (raise-arguments-error (element-type-name (type-of el)) (format "its ~a gave something else than it has to" name) "gave" v "wanted" ok?))
  v)

;; ---- a view that keeps to itself (rally #411) ---------------------------------------------------------------------------
;;
;; An edge is the element that holds an owner's view (elements/owned-view.rkt). What Rally looks up by a name in the tree stops at one,
;; and so does what an owner's code can walk to: from its own elements up to the edge, and all that is in them.
(define (element-edge? el) (element-datum el 'edge? #f))
(define (mark-edge! el) (hash-set! (element-data el) 'edge? #t))
;; Whether the code that runs may have el: the program's any, an owner's what it made and what is in that.
(define (element-within-reach? el)
  (define o (current-owner))
  (or (not o) (let up ([e el]) (and e (or (eq? (element-owner e) o) (up (element-parent e)))))))

;; What is kept of an element besides its properties, by the element's own type and by the engine: a mutable table,
;; made when it is first asked for. element-datum reads it without making one, and gives default back
;; as it is, a procedure too; what looks at every element uses that, since most keep nothing (rally #162).
(define (element-data el)
  (or (element-data* el)
      (let ([made (make-hasheq)]) (set-element-data*! el made) made)))
(define (element-datum el key default)
  (define data (element-data* el))
  (if data (hash-ref data key (lambda () default)) default))
;; Whether el clips decides where all in it shows, past el's edge too, so that is painted again: both what shows before the
;; change and what shows after it.
(define (set-local! el name v) (change-locals! el name (hash-set (element-locals el) name v)))
(define (change-locals! el name locals)
  (define host (and (eq? name 'clip-children?) (element-host (element-root el))))
  (when host ((tree-host-subtree host) el '(paint)))
  (set-element-locals! el locals)
  (when host ((tree-host-subtree host) el '(paint))))

;; An element's type now: the one it was made of, or what has replaced that since.
(define (type-of el) (latest (element-type el)))
;; For a reload: brings el's type up to date, and marks it for everything the type decides; -> whether it changed.
(define (refresh-type! el)
  (define now (type-of el))
  (and (not (eq? now (element-type el)))
       (begin (set-element-type! el now) (invalidate! el all-kinds) #t)))
(define (element-is? v c) (and (element? v) (eq? (type-of v) (latest c))))

(define next-id 0)
;; A process-unique id, from the same counter as elements' ids: accessibility.rkt gives one to each row of a
;; virtualized view, which is a node of the accessibility tree but not an element.
(define (fresh-element-id) (set! next-id (add1 next-id)) next-id)
;; What is told of each element made, or #f: for a program that is being developed (reload.rkt).
(define made-hook #f)
(define (set-element-made-hook! h) (set! made-hook h))
(define (make-element c #:key [key #f])
  (define el (new-element (latest c) key))
  (when made-hook (made-hook el))
  el)
(define (new-element c key)
  (set! next-id (add1 next-id))
  (element next-id c key #f '() '() (hasheq) (hasheq) (seteq*) all-kinds
           no-size no-bounds #f #f #f (current-owner) #f #f #f #f '()))
;; A control is made of elements, and the one that a person would call the control says so (rally #462): what define-control
;; makes is marked with its name. One made of another control is both, and its own name comes first.
(define (mark-control! el name) (set-element-controls! el (cons name (remq name (element-controls el)))))
(define (element-control el) (let ([names (element-controls el)]) (and (pair? names) (car names))))
(define (control? v name) (and (element? v) (memq name (element-controls v)) #t))
(define no-size (size 0 0))
(define no-bounds (rect 0 0 0 0))
(define (seteq*) '())

;; The constructor: keywords set properties, positional arguments are children (#f dropped, a list taken apart), and a
;; non-element first argument sets the type's content property. It accepts exactly the type's
;; properties as keywords (plus #:key), so procedure-keywords lists them and Racket rejects any other
;; at the call; each value, or a signal's current value, is checked against its property's
;; contract, blaming the caller.
(define (element-constructor c)
  (define (check! name v) (check-argument (element-type-name c) (type-property c name) v))
  (define proc
    (make-keyword-procedure
     (lambda (kws vals . args)
       (define el (make-element c))
       (for ([k (in-list kws)] [v (in-list vals)])
         (define name (string->symbol (keyword->string k)))
         (cond
           [(eq? name 'key) (set-element-key! el v)]
           [(and (type-property c name) (signal? v)) (check! name v) (bind-property! el name v)]
           [(type-property c name) (check! name v) (set-local! el name v)]
           [else (raise-arguments-error (element-type-name c) (format "no property ~a" name))]))
       (define rest
         (cond
           [(and (pair? args) (not (element? (car args))) (car args) (element-type-content c))
            (check! (element-type-content c) (car args))
            (if (signal? (car args))
                (bind-property! el (element-type-content c) (car args))
                (set-local! el (element-type-content c) (car args)))
            (cdr args)]
           [else args]))
       (for ([ch (in-list (flatten rest))] #:when ch)
         (unless (element? ch) (raise-argument-error (element-type-name c) "element?" ch))
         (add-child! (element-type-name c) el ch))
       el)))
  (element-constructor-of (element-type-name c) proc c))
;; What may stand among an element's children: #f is none, and a list is the children in it (rally #289).
(define child/c (flat-rec-contract child/c #f element? (listof child/c)))
;; A constructor of elements of type c, or of what a control makes of one: without the properties named in `without`,
;; with `own`, properties of its own that go before the type's.
(define (element-constructor-of name proc c #:own [own '()] #:without [without '()]
                                #:rest [rest #f]
                                #:result [result (flat-named-contract (string->symbol (format "~a?" (element-type-name c))) (lambda (v) (element-is? v c)))])
  (define hidden (append without (map property-spec-name own)))
  (define its (for/list ([p (in-list (type-properties c))] #:unless (memq (property-spec-name p) hidden)) p))
  (define content (let ([n (element-type-content c)]) (and n (null? own) (not (memq n without)) (type-property c n))))
  (make-constructor name proc (append own its)
                    #:own (if (null? own) (filter (lambda (p) (not (hash-ref (element-type-props base-type) (property-spec-name p) #f))) its) own)
                    #:result result
                    #:rest (cond [rest rest]
                                 [(pair? own) (listof any/c)]
                                 [content (or/c (listof child/c) (cons/c (or/c signal? (property-spec-contract content)) (listof child/c)))]
                                 [else (listof child/c)])))

;; A property that follows a signal: its local value is the signal's, now and after
;; each change. Binding is one way, as in gui-easy: data flows down, and a control reports a change
;; through its callback without writing into the signal; the caller decides whether to store it.
;; The element observes the signal while it is in a root (link!, below). One in no root hears nothing,
;; costs nothing when the signal changes, and leaves nothing behind on it; it takes the signal's value
;; as it joins a root. The observer holds the element weakly all the same, for a root that is dropped
;; without being closed.
(define (bind-property! el name o)
  (define p (the-property el name))
  (set-local! el name (signal-ref o))
  (hash-set! (hash-ref! (element-data el) 'bindings make-hasheq) name o)
  (define wb (make-weak-box el))
  (define (follow! v)
    (define e (weak-box-value wb))
    (cond [e (check-bound-value e p o v) (set-checked-property! e p v)]
          [else signal-drop]))
  (link! el name
         (lambda ()
           (begin0 (signal-observe-weakly! o follow!)
                   (invoke-callback #:element el #:name name (lambda ()
                                      (define v (signal-peek o))
                                      (unless (equal? v (hash-ref (element-locals el) name none)) (follow! v))))))))
;; A bound property's later values meet its contract too, or the element keeps the value it has and
;; the error, which names the signal, goes to the invoker: the code that set the signal is at fault,
;; not the painter that would have met the value. check-bound-values? turns the check off.
(define check-bound-values? (make-parameter #t))
(define (check-bound-value el p o v)
  (when (and (check-bound-values?) (not (property-accepts? p v)))
    (raise-arguments-error
     (element-type-name (type-of el))
     (format "the signal bound to #:~a took a value the property does not accept" (property-spec-name p))
     "expected" (unquoted-printing-string (format "~a" (contract-name (property-spec-contract p))))
     "given" v "signal" o)))
(define (element-binding el name) (hash-ref (element-datum el 'bindings (hasheq)) name #f))
;; A control's own change to a property (a checkbox's checked?, a field's text): it takes effect when
;; the property is not bound to a signal (an uncontrolled control). A bound one shows what the
;; signal says, so the change shows once the caller's callback stores it.
(define (set-uncontrolled! el name v)
  (unless (element-binding el name)
    ;; the person's, for carry-state!: with what the element was given before
    (hash-ref! (hash-ref! (element-data el) 'touched make-hasheq) name (lambda () (hash-ref (element-locals el) name none)))
    (set-property! el name v)))

;; ---- values -----------------------------------------------------------------------------------------

(define (the-property el name)
  (or (type-property (type-of el) name)
      (raise-arguments-error 'property (format "~a has no property ~a" (element-type-name (type-of el)) name))))
(define (the-property-at el place name)
  (or (type-property-at (type-of el) place)
      (raise-arguments-error 'property (format "~a has no property ~a" (element-type-name (type-of el)) name))))

(define none (string->uninterned-symbol "none"))
;; A property's value comes from the first of three sources: the argument (a constant, a signal's
;; value, or an element's own change to a property nobody bound), the element style (the theme's
;; rules for the element's type, states and style class), the default. Theme, direction and scale
;; are context instead: set on a subtree, read by its descendants.
(define (property-from-spec el name p)
  (define v (hash-ref (element-locals el) name none))
  (cond
    [(not (eq? v none)) (values v 'argument)]
    [(not (eq? (hash-ref (element-style-map el) name none) none)) (values (hash-ref (element-style-map el) name) 'style)]
    [(property-spec-inherits? p)
     (define c (element-context el))
     (define from-above (hash-ref (context-inherited c) name none))
     (cond
       [(not (eq? from-above none)) (values from-above 'context)]
       [(let ([host (element-host (context-top c))]) (and host (hash-ref ((tree-host-context host)) name #f)))
        => (lambda (v) (values v 'context))]
       [else (values (property-spec-default p) 'default)])]
    [else (values (property-spec-default p) 'default)]))
(define (property-source el name)
  (property-from-spec el name (the-property el name)))
(define (property-source-at el place name)
  (property-from-spec el name (the-property-at el place name)))
(define (property/name el name) (let-values ([(v src) (property-source el name)]) v))
(define (property-at el place name) (let-values ([(v src) (property-source-at el place name)]) v))
;; A quoted name keeps its place in a box of that call. The first read of the name finds the place;
;; later reads take the spec from the type's vector. A name that is not quoted still looks the hash up.
(define (property/quoted el name cell)
  (define place (unbox cell))
  (cond
    [place (property-at el place name)]
    [else
     (define found (property-place name))
     (cond
       [found (set-box! cell found) (property-at el found name)]
       [else (property/name el name)])]))
(begin-for-syntax
  (define (quoted-property-name stx)
    (syntax-case stx (quote)
      [(quote n) (identifier? #'n) #t]
      [_ #f])))
(define-syntax (property stx)
  (syntax-case stx ()
    [(property el name)
     (if (quoted-property-name #'name)
         (with-syntax ([cell (datum->syntax stx (box #f))])
           #'(property/quoted el name cell))
         #'(property/name el name))]))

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
  (and (if (eq? v none) (property-spec-default (hash-ref (element-type-props base-type) name)) v) #t))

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

;; An element's style map, set by style.rkt: a style may give context too.
(define (set-style-map! el m)
  (define old (element-style-map el))
  (unless (eq? old m)
    (set-element-style-map! el m)
    (unless (for/and ([name (in-list context-names)])
              (equal? (hash-ref old name none) (hash-ref m name none)))
      (context-changed!))))

(define (changed! el p)
  ;; inherited values, and enabled? and visible?, which hold for a whole subtree, reach the descendants
  (cond
    [(context-name? (property-spec-name p))
     (context-changed!)
     (invalidate-subtree! el (property-spec-affects p))]
    [else (invalidate! el (property-spec-affects p))])
  (define watchers (element-datum el 'watchers #f))
  (when watchers
    (for ([w (in-list watchers)] #:when (memq (property-spec-name p) (car w))) ((cdr w)))))
;; Runs proc after each change of a property of el's own that names has, however it came (a set, a signal, a
;; rebuild): for a control made of several elements, one of which shows what another's properties say.
(define (watch-properties! el names proc)
  (for ([n (in-list names)]) (the-property el n))
  (hash-update! (element-data el) 'watchers (lambda (ws) (append ws (list (cons names proc)))) '()))
(define (set-property! el name v)
  (unbroken
    (define p (the-property el name))
    (unless (or (equal? (hash-ref (element-locals el) name none) v) (property-accepts? p v)) (refuse-value el p v))
    (set-checked-property! el p v)))
;; The same for a value that was looked at already, as a signal's is, or that nobody wants looked at (check-bound-values?).
(define (set-checked-property! el p v)
  (unbroken
    (define name (property-spec-name p))
    (unless (equal? (hash-ref (element-locals el) name none) v)
      (check-thread! 'set-property! el)
      (set-local! el name v)
      (changed! el p))))
;; A value that a property's contract refuses would be met by the layout or the painter, and stop the whole window there (#507).
(define (refuse-value el p v)
  (raise-arguments-error 'set-property! "the property does not accept this value"
                         "element" (unquoted-printing-string (format "~a" (element-type-name (type-of el))))
                         "property" (unquoted-printing-string (format "#:~a" (property-spec-name p)))
                         "expected" (unquoted-printing-string (format "~a" (contract-name (property-spec-contract p))))
                         "given" v))
(define (clear-property! el name)
  (unbroken
    (define p (the-property el name))
    (when (hash-has-key? (element-locals el) name)
      (check-thread! 'clear-property! el)
      (change-locals! el name (hash-remove (element-locals el) name))
      (changed! el p))))

;; What a callback property (or a key binding) holds, called through the invoker, exactly once: an
;; action, a thunk or a value callback. Nothing happens when it is #f.
(define (run-callback! el name . args)
  (define f (property el name))
  (when f (apply perform #:element el #:name name f args))
  (void))
;; ---- the tree ---------------------------------------------------------------------------------------

;; An element's children are a list, which every reader walks. Children appended since the list was
;; last read wait, newest first, in `appended`, and join it at the next read: appending is constant
;; time, and building n children one at a time is linear (rally #131).
(define (element-children el)
  (define more (element-appended el))
  (cond
    [(null? more) (element-kids el)]
    [else
     (define all (append (element-kids el) (reverse more)))
     (set-element-kids! el all)
     (set-element-appended! el '())
     all]))
(define (set-element-children! el kids) (set-element-kids! el kids) (set-element-appended! el '()))

;; An element is in one container, and goes into another once it is taken out of the first: taken
;; silently, it would vanish from a tree whose code still counts on it (rally #63). who: what is
;; asked to hold it.
(define (check-free! who child [container #f])
  (define (refuse why . fields) (apply raise-arguments-error who why "element" child fields))
  (define into (if container (list "new container" container) '()))
  (cond
    [(element-parent child)
     => (lambda (p) (apply refuse "the element is already in a container; take it out first, with remove-child!" "its container" p into))]
    [(element-host child) (apply refuse "the element is already the top of a root or an overlay" into)]
    [(and container (eq? child (element-root container))) (apply refuse "the element would be inside itself" into)]))

;; child, with its subtree, is now parent's: every element of the subtree is marked as new, in one
;; walk that climbs nowhere, and the tree's host hears of the subtree once.
(define (adopt! parent child)
  (set-element-parent! child parent)
  (context-changed!)
  (mark-subtree! child all-kinds)
  (define host (element-host (element-root parent)))
  (when host
    ((tree-host-subtree host) child all-kinds)
    (join! child host)))
(define (orphan! child)
  (define host (element-host (element-root child)))
  (when host ((tree-host-leaving host) child))
  (damage! child)                     ; where it was
  (set-element-parent! child #f)
  (context-changed!)
  (when host (leave! child host)))

(define (insert-child! parent child i)
  (unbroken
    (check-thread! 'insert-child! parent)
    (check-free! 'insert-child! child parent)
    (define-values (before after) (split-at (element-children parent) i))
    (set-element-children! parent (append before (cons child after)))
    (adopt! parent child)
    (invalidate! parent '(measure accessibility))))
(define (append-child! parent child) (add-child! 'append-child! parent child))
(define (add-child! who parent child)
  (unbroken
    (check-thread! who parent)
    (check-free! who child parent)
    (set-element-appended! parent (cons child (element-appended parent)))
    (adopt! parent child)
    (invalidate! parent '(measure accessibility))))
(define (remove-child! parent child)
  (unbroken
    (check-thread! 'remove-child! parent)
    (unless (eq? (element-parent child) parent)
      (raise-arguments-error 'remove-child! "the element is not in that container" "element" child "container" parent))
    (orphan! child)
    (set-element-children! parent (remq child (element-children parent)))
    (invalidate! parent '(measure accessibility))))
;; parent's children become exactly `children`, in one pass: those that leave are let go, those that
;; arrive are adopted, and those that stay keep everything, wherever they now stand (the parent is
;; laid out again and places them).
(define (set-children! parent children)
  (replace-children! parent children)
  ;; children that are made only when they are laid out, of an element that carry-state! found without any
  (define from (and (pair? children) (element-datum parent 'carry-from #f)))
  (when from
    (hash-remove! (element-data parent) 'carry-from)
    (carry-children! (car from) children (cdr from))))
;; The same for a layout that is still gathering its children, since it has to have them to know which it wants: what
;; carry-state! has for them waits until it has them all, and says so with set-children!.
(define (replace-children! parent children)
  (unbroken
    (check-thread! 'set-children! parent)
    (define old (element-children parent))
    (unless (and (= (length old) (length children)) (andmap eq? old children))
      (define staying (for/hasheq ([c (in-list children)]) (values c #t)))
      (unless (= (hash-count staying) (length children))
        (raise-arguments-error 'set-children! "an element is given twice" "children" children))
      (define arriving (filter (lambda (c) (not (eq? (element-parent c) parent))) children))
      (for ([c (in-list arriving)]) (check-free! 'set-children! c parent))
      (for ([c (in-list old)] #:unless (hash-ref staying c #f)) (orphan! c))
      (set-element-children! parent children)
      (for ([c (in-list arriving)]) (adopt! parent c))
      (invalidate! parent '(measure accessibility)))))

(define (element-ancestors el) (let loop ([p (element-parent el)]) (if p (cons p (loop (element-parent p))) '())))
(define (element-root el) (let loop ([e el]) (if (element-parent e) (loop (element-parent e)) e)))
;; In tree order, without el; one cons per element.
(define (element-descendants el)
  (let walk ([kids (element-children el)] [after '()])
    (for/foldr ([acc after]) ([k (in-list kids)])
      (cons k (walk (element-children k) acc)))))
;; Of table, whose keys are elements, the entries (cons element value) of el and of what is in el; el #f: all of them. A frame asks
;; for each element that moves, so what it costs must not grow with a table that every row of a list is in (rally #448):
;; a small table is gone through, and in a large one the elements of el are looked up.
(define (entries-within table el)
  (define (entry e) (let ([v (hash-ref table e none)]) (if (eq? v none) '() (list (cons e v)))))
  (cond
    [(hash-empty? table) '()]
    [(not el) (hash->list table)]
    [(null? (element-children el)) (entry el)]
    [(< (hash-count table) 64)
     (filter (lambda (e+v) (or (eq? (car e+v) el) (memq el (element-ancestors (car e+v))))) (hash->list table))]
    [else (append* (entry el) (map entry (element-descendants el)))]))
(define (element-absolute-bounds el)
  (define b (element-bounds el))
  (let climb ([a (element-parent el)] [x (rect-x b)] [y (rect-y b)])
    (if a
        (let ([ab (element-bounds a)]) (climb (element-parent a) (+ x (rect-x ab)) (+ y (rect-y ab))))
        (rect x y (rect-w b) (rect-h b)))))

;; ---- in a root and out of it (rally #31) -----------------------------------------------------------
;;
;; An element is attached while its tree's top has a host: a root holds the tree, as its own or as
;; an overlay. What follows signals for it follows them only then, so an element that is gone, or kept
;; for later (a pane behind another tab, a closed popup's content), costs a signal nothing.
;;
;; Rally's own links, a bound property or a keyed view's list, start and stop at once, inside the
;; change that attaches or detaches: they run no application callback, and what joined the tree must
;; be up to date before it is laid out. An application's work (while-attached!) waits until the
;; frame's layout is done, so an element that was only moved never notices.
(define (attached? el) (and (element-host (element-root el)) #t))
;; A tree that shows somewhere is changed on the interface thread alone. One that is still being built is its maker's.
(define (check-thread! who el)
  (unless (or (on-interface-thread?) (not (attached? el))) (check-interface-thread who)))

;; start: begins what el follows under this key and gives the procedure that ends it.
(struct link (start [stop #:mutable]))
(define (link! el key start)
  (unlink! el key)
  (define l (link start #f))
  (hash-set! (hash-ref! (element-data el) 'links make-hasheq) key l)
  (when (attached? el) (start-link! l el)))
(define (unlink! el key)
  (define links (element-datum el 'links #f))
  (define l (and links (hash-ref links key #f)))
  (when l (hash-remove! links key) (stop-link! l)))
(define (start-link! l el) (unless (link-stop l) (run-as (element-owner el) (lambda () (set-link-stop! l ((link-start l)))))))
(define (stop-link! l [el #f])
  (define stop (link-stop l))
  (when stop (set-link-stop! l #f) (stop)))

;; el's subtree joined, or left, a tree that host holds.
(define ((through-subtree change-link!) el host)
  (let walk ([e el])
    (define links (element-datum e 'links #f))
    (when links (for ([l (in-list (hash-values links))]) (change-link! l e)))
    (when (element-datum e 'lives #f) ((tree-host-life host) e))
    (for-each walk (element-children e))))
(define join! (through-subtree start-link!))
(define leave! (through-subtree stop-link!))

;; The top of a tree gets a host, or loses it.
(define (set-host! el host)
  (define old (element-host el))
  (set-element-host! el host)
  (cond [(and host (not old)) (join! el host)]
        [(and old (not host)) (leave! el old)]))

;; Runs start each time el joins a root, under a custodian of its own that is shut down when el leaves:
;; a thread start makes ends then. When start gives a procedure, that is called first; signal-observe!
;; gives one. Gives el, so a view can wrap what it returns. running: #f, or (cons custodian stop).
(struct life (start custodian [running #:mutable]))
(define (while-attached! el start)
  (hash-update! (element-data el) 'lives (lambda (ls) (append ls (list (life start (current-custodian) #f)))) '())
  (define host (element-host (element-root el)))
  (when host ((tree-host-life host) el))
  el)
;; For the root, once layout is done: brings el's work in line with whether el is attached.
(define (settle-life! el)
  (for ([l (in-list (element-datum el 'lives '()))])
    (define running (life-running l))
    (cond
      [(and (attached? el) (not running)) (invoke-callback #:element el #:name 'while-attached! start-life! l)]
      [(and running (not (attached? el)))
       (set-life-running! l #f)
       (when (cdr running) (invoke-callback #:element el #:name 'while-attached! (cdr running)))
       (custodian-shutdown-all (car running))])))
(define (start-life! l)
  (define c (make-custodian (life-custodian l)))
  (set-life-running! l (cons c #f))        ; also when start raises: what it began ends with el
  (define stop (parameterize ([current-custodian c]) ((life-start l))))
  (when (procedure? stop) (set-life-running! l (cons c stop))))

;; ---- the person's state, when an element is made again (rally #151) --------------------------------
;;
;; A view that is run again from changed code makes new elements. What the person did to the old ones goes to those
;; made in their place: the properties a control changed itself (set-uncontrolled!), the signals it keeps
;; for a caller who gave none (own-signal!), and what its type #:keeps. A property or a signal goes only where the new
;; element was given the value that the old one was: other data, or another default in the code, wins (rally #308). Children are matched where their parents are, by key,
;; or as the next of their type without one; then what found no match there, since a view may put a field in a
;; new row, by key and type anywhere in it, in the order of the tree. paired is told of each two.
;; s holds what el was given, which is kept beside it.
(define (own-signal! el name s)
  (hash-set! (hash-ref! (element-data el) 'own-signals make-hasheq) name (cons s (signal-peek s))))
(define (carry-state! old new [paired void]) (carry-children! (list old) (list new) paired))
(define (carry-children! olds news paired)
  (define-values (left-old left-new) (carry-in-place! olds news paired))
  (define (whole els) (append-map (lambda (e) (cons e (element-descendants e))) els))
  (define-values (_o _n) (match-elements (whole left-old) (whole left-new) (lambda (o n) (carry-own! o n paired))))
  (void))
;; -> what found no match, of the old and of the new
(define (carry-in-place! olds news paired)
  (define below-old '()) (define below-new '())
  (define-values (left-old left-new)
    (match-elements olds news
      (lambda (o n)
        (carry-own! o n paired)
        (define-values (os ns) (carry-in-place! (element-children o) (element-children n) paired))
        (set! below-old (append below-old os))
        (set! below-new (append below-new ns)))))
  (values (append below-old left-old) (append below-new left-new)))
;; Calls (matched! old new) for each two of one type, those with one key first; -> those left over.
(define (match-elements olds news matched!)
  (define (pass olds news same?)
    (for/fold ([olds olds] [left '()] #:result (values olds (reverse left))) ([n (in-list news)])
      (define o (findf (lambda (o) (and (eq? (type-of o) (type-of n)) (same? (element-key o) (element-key n)))) olds))
      (cond [o (matched! o n) (values (remq o olds) left)]
            [else (values olds (cons n left))])))
  (define-values (olds1 news1) (pass olds news (lambda (a b) (and a (equal? a b)))))
  (pass olds1 news1 (lambda (a b) (not (or a b)))))
(define (carry-own! old new paired)
  (define was (or (element-data* old) (hasheq)))
  (for ([k (in-list (element-type-keeps (type-of new)))] #:when (hash-has-key? was k))
    (hash-set! (element-data new) k (hash-ref was k)))
  (for ([(name given) (in-hash (hash-ref was 'touched (hasheq)))])
    (define v (hash-ref (element-locals old) name none))
    (define p (type-property (type-of new) name))
    (when (and p (not (eq? v none)) (equal? given (hash-ref (element-locals new) name none)))
      (set-uncontrolled! new name v)))
  (define mine (element-datum new 'own-signals (hasheq)))
  (for ([(name s) (in-hash (hash-ref was 'own-signals (hasheq)))])
    (define to (hash-ref mine name #f))
    (when (and to (equal? (cdr s) (cdr to))) (signal-set! (car to) (signal-peek (car s)))))
  ;; children that it makes only when it is laid out are matched then (set-children!)
  (when (and (null? (element-children new)) (pair? (element-children old)))
    (hash-set! (element-data new) 'carry-from (cons (element-children old) paired)))
  (paired old new))

;; ---- inputs: rebuilding without redoing ----------------------------------------------------------
;;
;; What an element is made from, as a value: its type, its key, its arguments (property name -> value
;; or signal) and its children (inputs, or elements already made). Code that runs a view again gives
;; the new inputs to the element made from the old ones. The type's property table says which
;; arguments changed; only those are set, and an element and subtree whose inputs are the same are
;; not touched at all (docs/DESIGN.md §6, "Skipping unchanged subtrees"; rally #146).
(struct inputs (type key arguments children))

;; (inputs type #:prop value ... child ...): takes what type's constructor takes, and checks as much,
;; but makes nothing. A child is inputs or an element, #f is dropped and a list taken apart.
(define make-inputs
  (make-keyword-procedure
   (lambda (kws vals c . args)
     (unless (element-type? c) (raise-argument-error 'inputs "element-type?" c))
     (define content (element-type-content c))
     (define (child? v) (or (inputs? v) (element? v)))
     (define content? (and content (pair? args) (car args) (not (child? (car args)))))
     (define kids (filter values (flatten (if content? (cdr args) args))))
     (define-values (key given)
       (for/fold ([key #f] [given (if content? (hasheq content (car args)) (hasheq))])
                 ([k (in-list kws)] [v (in-list vals)])
         (define name (string->symbol (keyword->string k)))
         (if (eq? name 'key) (values v given) (values key (hash-set given name v)))))
     (checked-inputs c key given kids))))
;; The same from a hash of the arguments, by property name.
(define (checked-inputs c key given kids)
  (for ([k (in-list kids)] #:unless (or (inputs? k) (element? k)))
    (raise-argument-error (element-type-name c) "(or/c inputs? element?)" k))
  (for ([(name v) (in-hash given)])
    (unless (type-property c name) (raise-arguments-error (element-type-name c) (format "no property ~a" name)))
    (check-argument (element-type-name c) (type-property c name) v))
  (define twice (check-duplicates (filter values (map child-key kids))))
  (when twice (raise-arguments-error (element-type-name c) "two children have one key" "key" twice))
  (inputs c key given kids))

;; The same inputs under another key: a keyed view's items name their elements.
(define (inputs-type-now i) (latest (inputs-type i)))
(define (inputs-with-key i key) (struct-copy inputs i [key key]))

(define (child-key k) (if (inputs? k) (inputs-key k) (element-key k)))

;; Whether b asks for what a did. An argument the table marks #:incomparable never is the same.
(define (same-inputs? a b)
  (and (eq? (inputs-type-now a) (inputs-type-now b))
       (equal? (inputs-key a) (inputs-key b))
       (same-arguments? (inputs-type-now a) (inputs-arguments a) (inputs-arguments b))
       (let loop ([as (inputs-children a)] [bs (inputs-children b)])
         (cond [(null? as) (null? bs)]
               [(null? bs) #f]
               [else (and (same-child? (car as) (car bs)) (loop (cdr as) (cdr bs)))]))))
(define (same-child? a b)
  (if (and (inputs? a) (inputs? b)) (same-inputs? a b) (eq? a b)))
(define (same-arguments? c as bs)
  (and (= (hash-count as) (hash-count bs))
       (for/and ([(name v) (in-hash as)])
         (define new (hash-ref bs name none))
         (and (not (eq? new none)) (property-same? (type-property c name) v new)))))

;; The inputs el was last given, or #f for an element its constructor made.
(define (element-inputs el) (element-datum el 'inputs #f))

(define (inputs->element i [within #f])
  (define el (make-element (inputs-type-now i) #:key (inputs-key i)))
  (for ([(name v) (in-hash (inputs-arguments i))])
    (if (signal? v) (bind-property! el name v) (set-local! el name v)))
  (for ([k (in-list (inputs-children i))])
    (append-child! el (cond [(inputs? k) (inputs->element k within)] [else (release! k within) k])))
  (hash-set! (element-data el) 'inputs i)
  el)

;; The element for i, given the one made from earlier inputs: el itself, with what changed set, when
;; its type and key are i's; else a new one, for the caller to put in el's place. An element among the
;; children may stand elsewhere in the new inputs than in the old: it moves. within: the element whose
;; update this is part of.
(define (update-element! el i [within el])
  (define old (element-inputs el))
  (cond
    [(not (and old (eq? (inputs-type-now old) (inputs-type-now i)) (equal? (inputs-key old) (inputs-key i)))) (inputs->element i within)]
    [(same-inputs? old i) el]
    [else
     (update-arguments! el (inputs-arguments old) (inputs-arguments i))
     (update-children! el (inputs-children i) within)
     (hash-set! (element-data el) 'inputs i)
     el]))

;; old and new: hashes from a property's name to the value or signal given for it. Sets on el what
;; differs. For a control its own procedure made, whose element has no inputs of its own.
(define (update-arguments! el old new)
  (for ([name (in-hash-keys old)] #:unless (hash-has-key? new name) #:when (type-property (type-of el) name))
    (unbind! el name)
    (clear-property! el name))
  (for ([(name v) (in-hash new)])
    (define p (the-property el name))
    (unless (property-same? p (hash-ref old name none) v)
      (unbind! el name)
      (cond [(signal? v) (define before (hash-ref (element-locals el) name none))
                         (bind-property! el name v)
                         (unless (property-same? p before (signal-ref v)) (changed! el p))]
            [(property-spec-comparable? p) (set-property! el name v)]
            [else (set-local! el name v) (changed! el p)]))))
(define (unbind! el name)
  (when (element-binding el name)
    (hash-remove! (hash-ref (element-data el) 'bindings) name)
    (unlink! el name)))
;; k, an element given among inputs, leaves the container it has inside `within`, whose new inputs say
;; where it is now. In any other container it stays, and to put it here is an error.
(define (release! k within)
  (define p (element-parent k))
  (when (and p within (memq within (element-ancestors k))) (remove-child! p k)))

;; A child with a key continues the old child with that key; one without continues the next old child
;; without, in order, when the types agree.
(define (update-children! el new within)
  (define old (element-children el))
  (define by-key (for/hash ([c (in-list old)] #:when (element-key c)) (values (element-key c) c)))
  (define kids
    (for/fold ([acc '()] [unkeyed (filter (lambda (c) (not (element-key c))) old)] #:result (reverse acc))
              ([k (in-list new)])
      (define key (child-key k))
      (define was (if key (hash-ref by-key key #f) (and (pair? unkeyed) (car unkeyed))))
      (values (cons (cond [(element? k) (unless (eq? (element-parent k) el) (release! k within)) k]
                          [was (update-element! was k within)]
                          [else (inputs->element k within)])
                    acc)
              (if (or key (null? unkeyed)) unkeyed (cdr unkeyed)))))
  (unless (and (= (length kids) (length old)) (andmap eq? kids old)) (set-children! el kids)))

;; ---- states and flags -------------------------------------------------------------------------------

(define (has-state? el s) (and (memq s (element-states el)) #t))
(define (add-state! el s)
  (unless (has-state? el s) (set-element-states! el (cons s (element-states el))) (invalidate! el '(style paint accessibility))))
(define (remove-state! el s)
  (when (has-state? el s) (set-element-states! el (remq s (element-states el))) (invalidate! el '(style paint accessibility))))
;; For a type whose own #:on-event follows the pointer while it is pressed (a text's selection, a divider), called at
;; the 'pointer-down: the press drags nothing by #:drag, neither el nor what el is in.
(define (claim-press! el)
  (define host (element-host (element-root el)))
  (when host ((tree-host-claim-press host) el))
  (void))
(define (set-state! el s on?) (if on? (add-state! el s) (remove-state! el s)))

(define all-kinds '(measure paint style accessibility))
(define (flag? el f) (and (memq f (element-flags el)) #t))
(define (clear-flag! el f) (set-element-flags! el (remq f (element-flags el))))
;; Marks el for what changed, and tells the tree's host, which schedules a frame and records damage
;; for 'paint. 'measure climbs: each ancestor is marked, so the next frame lays out the path, up to
;; the nearest relayout boundary (docs/DESIGN.md §6, rally #133): an ancestor whose size does not
;; follow its content, because it was laid out under tight constraints or its type says so. The climb
;; stops there, and the host is told where (layout) and lays out from it. It goes on past a
;; boundary whose natural size someone asked for since it last changed (a grid's auto column holds a
;; child tight at a size that came from the child), and to the top in a tree no host holds, which
;; nothing would lay out from a boundary. element-boundary? is #t for a boundary; layout.rkt's
;; layout-child! sets it, and gives 'measured to an element whose tight size its parent took from a
;; loose layout of it (a grid's auto row).
;; 'arrange is for a change inside el that leaves its own size as it is (a text scrolled under the
;; elements in it): el alone is laid out again when it is a boundary, else it is as 'measure.
(define (invalidate! el kinds0)
  (define alone? (and (memq 'arrange kinds0) (not (memq 'measure kinds0)) (eq? (element-boundary? el) #t) (element-host (element-root el)) #t))
  (define kinds (if alone? (remq 'arrange kinds0) kinds0))
  (when alone?
    (unless (flag? el 'measure) (set-element-flags! el (cons 'measure (element-flags el))))
    ((tree-host-layout (element-host (element-root el))) el))
  (for ([k (in-list kinds)])
    (unless (flag? el k) (set-element-flags! el (cons k (element-flags el)))))
  ;; a child that draws with this element's look changes when this one does, and is marked even when
  ;; this one is clipped away before it can paint and pass the change on by its stamp
  (when (memq 'paint kinds)
    (for ([c (in-list (element-children el))] #:when (property c 'look-from))
      (invalidate! c '(paint))))
  (define host (element-host (element-root el)))
  (when (or (memq 'measure kinds) (memq 'arrange kinds))
    (set-element-intrinsic! el #f)
    (forget-min-content! el)
    (define stop
      (let climb ([e el])
        (define p (element-parent e))
        (cond
          [(not p) e]
          [else
           (define asked? (and (or (element-intrinsic p) (real? (element-min-content p #f))) (not (fixed-size? p))))
           (set-element-intrinsic! p #f)
           (forget-min-content! p)
           (unless (flag? p 'measure) (set-element-flags! p (cons 'measure (element-flags p))))
           (if (and host (eq? (element-boundary? p) #t) (not asked?)) p (climb p))])))
    (when host ((tree-host-layout host) stop)))
  (when host ((tree-host-invalidated host) el kinds)))
;; Where el is drawn, with the shadows on it, is to be painted again, and el's painter need not run for it: for an
;; element that moved or goes. What it draws is the same at its new place, so its kept list serves (root.rkt).
(define (damage! el)
  (define host (element-host (element-root el)))
  (when host ((tree-host-damaged host) el)))
;; Its width and height are both given: its natural size is those, whatever it holds.
(define (fixed-size? el) (and (property el 'width) (property el 'height) #t))

;; el's painter is to run again when el is next painted, and nothing is damaged and nothing inside el
;; is drawn again for it: for what changes what the painter may read without changing where anything
;; is or what el's properties say (its layout ran again).
(define (mark-repaint! el)
  (unless (flag? el 'repaint) (set-element-flags! el (cons 'repaint (element-flags el)))))

;; Whether el clips its children to its bounds: a repaint boundary (docs/DESIGN.md §6, rally #147).
(define (element-clips? el)
  (or (element-type-repaint-boundary? (type-of el)) (and (property el 'clip-children?) #t)))
;; What an element that clips shows its children through, in its own coordinates: all of its bounds, or
;; the part of them its layout set aside (a scroll area's view beside its bars, rally #177). Children are
;; drawn, damaged and found by the pointer only inside it.
(define (element-clip-rect el)
  (define b (element-bounds el))
  (define all (rect 0 0 (rect-w b) (rect-h b)))
  (define part (element-datum el clip-key #f))
  (if part (rect-intersect all part) all))
(define (set-element-clip-rect! el r)
  (if r (hash-set! (element-data el) clip-key r) (hash-remove! (element-data el) clip-key)))
(define clip-key (string->uninterned-symbol "clip-rect"))
;; What a paint change of el can show of: its bounds in the top's coordinates, cut by every ancestor
;; that clips. One climb. cut-by-ancestors: the same for a rectangle in the coordinates of el's parent.
(define (element-damage-bounds el) (cut-by-ancestors el (element-bounds el)))
;; All that el's subtree can show of, in the top's coordinates: what the ancestors that clip leave.
(define (element-clip-bounds el) (cut-by-ancestors el everywhere))
(define everywhere (rect -1e9 -1e9 2e9 2e9))
(define (cut-by-ancestors el r0)
  (let climb ([e el] [r r0])       ; r: in the coordinates of e's parent
    (define p (element-parent e))
    (cond
      [(not p) r]
      [else
       (define pb (element-bounds p))
       (define in-child (if (element-type-child-boundaries? (type-of p)) (rect-intersect r (element-bounds e)) r))
       (define in-parent (if (element-clips? p) (rect-intersect in-child (element-clip-rect p)) in-child))
       (climb p (rect-translate in-parent (rect-x pb) (rect-y pb)))])))
;; Visible, with every ancestor.
(define (element-shown? el) (context-visible? (element-context el)))

;; Marks every element of el's subtree, el too, in one walk that climbs nowhere.
(define (mark-subtree! el kinds)
  (define measure? (memq 'measure kinds))
  (let mark! ([e el])
    (define flags (element-flags e))
    (set-element-flags! e (if (eq? kinds all-kinds)
                              all-kinds
                              (for/fold ([fs flags]) ([k (in-list kinds)]) (if (memq k fs) fs (cons k fs)))))
    (when measure? (set-element-intrinsic! e #f) (forget-min-content! e))
    (for ([k (in-list (element-children e))]) (mark! k))))
;; invalidate! for el and all its descendants: one walk down, one climb, and the host hears of el
;; and then once of the subtree, not once of each element.
(define (invalidate-subtree! el kinds)
  (mark-subtree! el kinds)
  (invalidate! el kinds)
  (define host (element-host (element-root el)))
  (when host ((tree-host-subtree host) el kinds)))

(define (element-visible? el) (and (property el 'visible?) #t))
;; Whether a panel lays el out among its children: a popup (an #:out-of-flow? type) is
;; laid out at no size and shown above the tree instead.
(define (element-in-flow? el)
  (and (element-visible? el) (not (element-type-out-of-flow? (type-of el)))))
;; Enabled, and visible, with every ancestor: from the element's context, so neither walks.
(define (element-enabled? el) (context-enabled? (element-context el)))
(define (element-focusable? el)
  (define f (element-type-focusable? (type-of el)))
  (and (if (procedure? f) (call-hook el event focusable? element-type-focusable? #f) f)
       (let ([c (element-context el)]) (and (context-enabled? c) (context-visible? c)))))

;; The states a element style's rules see: the element's own (hover, pressed, focused, ...), the
;; type's (a checkbox adds checked), and disabled when it or an ancestor is not enabled.
(define (element-style-states el)
  (append (element-states el) (call-hook el paint states element-type-states '())
          (if (element-enabled? el) '() '(disabled))))
