#lang racket/base
;; Elements (layer 1; design §6): the retained tree. An element is one struct plus an immutable
;; per-class descriptor (an eclass), declared with define-element. Dispatch is a field reference;
;; the descriptor lists its properties and hooks, so tools can enumerate them.
;;
;;   (define-element name option ...)      defines name-class, name? and the constructor `name`
;;     #:extends   a class to inherit properties and hooks from (default: base-class)
;;     #:props     (props [prop-name default affect ... maybe #:inherits] ...)
;;     #:content   the property a first positional argument sets: (button "OK")
;;     #:intrinsic (el -> size)         natural size, side-effect free (cached by the layout)
;;     #:layout    (el bc -> size)      size under constraints; a panel lays out and places its children
;;     #:paint     (el g w h -> any)    draws at the element's origin, under its theme
;;     #:hit       (el x y -> boolean)  whether a point (element coordinates) is the element's
;;     #:on-event  (el ev -> boolean)   the class's own handling of a routed event; #t stops it
;;     #:focusable? boolean or (el -> boolean)
;;     #:role      the accessibility role (AccessKit's vocabulary), a symbol
;;     #:a11y      what the semantic tree asks of the class beyond its role (a11y.rkt): a hash of
;;                 'value 'states 'actions 'children 'active, each a procedure of the element
;;
;;   (name #:prop value ... child ...)  a new element; an unknown keyword is an error naming the
;;                                       closest property; #f children are dropped
;;   prop-ref  set-prop!  clear-prop!  set-anim-prop!   values by the levels of prop.rkt
;;   element-children  append-child!  remove-child!  element-ancestors  element-root
;;   add-state!  remove-state!  has-state?               'hover 'pressed 'focused 'disabled 'checked ...
;;   invalidate!                                         flags: 'measure 'arrange 'paint 'a11y 'style
;;
;; Each element has a process-unique id, also its accessibility node id, and a key for the view
;; layer's matching. The tree belongs to the interface thread.
(require racket/list racket/string racket/contract/base (for-syntax racket/base racket/syntax)
         "prop.rkt" "geom.rkt" "obs.rkt")
(provide define-element props (struct-out eclass) base-class
         element? element-id element-class element-key set-element-key! element-parent element-children
         element-size element-bounds set-element-size! set-element-bounds! element-last-c set-element-last-c!
         element-intrinsic set-element-intrinsic! element-flags element-data element-states
         element-style-map element-theme-map set-element-maps!
         element-owner set-element-owner!
         class-is? class-prop class-props element-is?
         prop-ref set-prop! clear-prop! set-anim-prop! prop-level
         append-child! insert-child! remove-child! set-children! element-ancestors element-root
         element-absolute-bounds element-descendants
         add-state! remove-state! has-state? set-state!
         invalidate! clear-flag! flag?
         element-focusable? element-visible? element-enabled? element-style-states
         make-element bind-prop! element-binding set-uncontrolled! fresh-element-id
         size/c handler/c callback/c element-in-flow?)

;; ---- classes --------------------------------------------------------------------------------------

(struct eclass (name super props content intrinsic layout paint hit on-event focusable? role states a11y))

(define (class-is? c target) (let loop ([c c]) (and c (or (eq? c target) (loop (eclass-super c))))))
(define (class-prop c name) (hash-ref (eclass-props c) name #f))
(define (class-props c) (hash-values (eclass-props c)))

;; (props [name default affect ... option ...] ...): a list of properties. An affect is measure,
;; arrange, paint, a11y or style; the options are #:inherits (it inherits) and #:contract c (a flat
;; contract on its values, checked by constructors).
(define-syntax (props stx)
  (syntax-case stx ()
    [(_ clause ...)
     #`(list
        #,@(for/list ([c (in-list (syntax->list #'(clause ...)))])
             (syntax-case c ()
               [(name default rest ...)
                (let loop ([rest (syntax->list #'(rest ...))] [affects '()] [inherits? #f] [contract #'any/c])
                  (cond
                    [(null? rest)
                     #`(make-prop 'name default #:inherits? #,inherits?
                                  #:affects '#,(if (null? affects) '(paint) (reverse affects))
                                  #:contract #,contract)]
                    [(eq? (syntax-e (car rest)) '#:inherits) (loop (cdr rest) affects #t contract)]
                    [(and (eq? (syntax-e (car rest)) '#:contract) (pair? (cdr rest)))
                     (loop (cddr rest) affects inherits? (cadr rest))]
                    [(identifier? (car rest)) (loop (cdr rest) (cons (syntax-e (car rest)) affects) inherits? contract)]
                    [else (raise-syntax-error 'props "expected an affect, #:inherits or #:contract" c (car rest))]))])))]))

;; Contracts the properties share.
(define size/c (or/c #f (>=/c 0)))
(define handler/c (or/c #f (procedure-arity-includes/c 1)))
(define (callback/c n) (or/c #f (procedure-arity-includes/c n)))

;; Every element's properties.
(define base-props
  (props [visible? #t measure paint a11y #:contract boolean?]
         [enabled? #t paint a11y style #:contract boolean?]
         [width #f measure #:contract size/c] [height #f measure #:contract size/c]
         [min-width 0 measure #:contract (>=/c 0)] [min-height 0 measure #:contract (>=/c 0)]
         [max-width +inf.0 measure #:contract (>=/c 0)] [max-height +inf.0 measure #:contract (>=/c 0)]
         [style-class #f style #:contract (or/c #f symbol?)]
         [theme #f #:inherits style paint measure]
         [direction 'ltr #:inherits measure #:contract (or/c 'ltr 'rtl)]
         [scale 1 #:inherits measure #:contract (>/c 0)]
         ;; attached: read by the parent
         [grow 0 measure #:contract (>=/c 0)] [align-self #f measure #:contract (or/c #f 'start 'center 'end 'stretch)]
         [grid-row 0 measure #:contract exact-nonnegative-integer?]
         [grid-column 0 measure #:contract exact-nonnegative-integer?]
         [row-span 1 measure #:contract exact-positive-integer?]
         [column-span 1 measure #:contract exact-positive-integer?]
         ;; handlers: (ev -> any), #t stops the event; or #f
         [on-click #f #:contract handler/c] [on-key #f #:contract handler/c]
         [on-pointer #f #:contract handler/c] [on-focus #f #:contract handler/c]
         ;; a string shown after the pointer rests on the element; (el ev -> menu element or #f)
         [tooltip #f #:contract (or/c #f string?)] [context-menu #f #:contract (or/c #f (procedure-arity-includes/c 2))]
         [name #f a11y #:contract (or/c #f string?)]
         ;; control: the control theme that styles the element, when not its class's (a pressable
         ;; that is a button is styled by 'button); look-from: draw with the parent's look, all of it
         ;; ('parent) or one part (a checkbox's mark draws the checkbox's 'box part), so content
         ;; follows the state of the control it is in
         [control #f style paint #:contract (or/c #f symbol?)]
         [look-from #f style paint #:contract (or/c #f symbol?)]
         ;; role: the accessibility role, when not its class's
         [role #f a11y #:contract (or/c #f symbol?)]
         ;; a panel that shows part of its children (a scroll view) clips them to its bounds
         [clip-children? #f paint #:contract boolean?]
         ;; backdrop: (el g w h -> any), drawn under the element's own paint and its children (a
         ;; toolbar's band, drawn from its control theme by a control function)
         [backdrop #f paint #:contract (or/c #f (procedure-arity-includes/c 4))]
         ;; roving: a group that is one stop in the Tab order. Tab enters it at the descendant last
         ;; focused (the first at the start); the arrow keys along its axis, Home and End move among
         ;; its focusable descendants, wrapping (the WAI-ARIA roving tab index)
         [roving #f #:contract (or/c #f 'horizontal 'vertical)]))

(define (default-intrinsic el) (size 0 0))
(define (default-layout el c)
  ;; a leaf: its natural size pulled inside the constraints
  (bc-constrain c ((eclass-intrinsic (element-class el)) el)))
(define base-class
  (eclass 'element #f (for/hasheq ([p (in-list base-props)]) (values (prop-name p) p)) #f
          default-intrinsic default-layout (lambda (el g w h) (void)) (lambda (el x y) #t)
          (lambda (el ev) #f) #f 'generic-container (lambda (el) '()) (hasheq)))

(define (make-eclass name #:extends [super base-class] #:props [ps '()] #:content [content #f]
                     #:intrinsic [intrinsic #f] #:layout [layout #f] #:paint [paint #f] #:hit [hit #f]
                     #:on-event [on-event #f] #:focusable? [focusable? 'inherit] #:role [role #f]
                     #:states [states #f] #:a11y [a11y #f])
  (eclass name super
          (for/fold ([h (eclass-props super)]) ([p (in-list ps)]) (hash-set h (prop-name p) p))
          (or content (eclass-content super))
          (or intrinsic (eclass-intrinsic super)) (or layout (eclass-layout super))
          (or paint (eclass-paint super)) (or hit (eclass-hit super)) (or on-event (eclass-on-event super))
          (if (eq? focusable? 'inherit) (eclass-focusable? super) focusable?)
          (or role (eclass-role super)) (or states (eclass-states super))
          ;; the class's own a11y entries over its super's (a11y.rkt reads them)
          (for/fold ([h (eclass-a11y super)]) ([(k v) (in-hash (or a11y (hasheq)))]) (hash-set h k v))))

(define-syntax (define-element stx)
  (syntax-case stx ()
    [(_ name opt ...)
     (with-syntax ([cls (format-id #'name "~a-class" #'name)]
                   [pred (format-id #'name "~a?" #'name)])
       #'(begin
           (define cls (make-eclass 'name opt ...))
           (define (pred v) (element-is? v cls))
           (define name (element-constructor cls))))]))

;; ---- elements -------------------------------------------------------------------------------------

(struct element (id class [key #:mutable] [parent #:mutable] [children #:mutable]
                 locals anims [style-map #:mutable] [theme-map #:mutable]
                 [states #:mutable] [flags #:mutable]
                 [size #:mutable] [bounds #:mutable] [last-c #:mutable] [intrinsic #:mutable]
                 [owner #:mutable] data))

(define (element-is? v c) (and (element? v) (class-is? (element-class v) c)))

(define next-id 0)
;; A process-unique id, from the same counter as elements' ids: a11y.rkt gives one to each row of a
;; virtualized view, which is a node of the semantic tree but not an element.
(define (fresh-element-id) (set! next-id (add1 next-id)) next-id)
(define (make-element c #:key [key #f])
  (set! next-id (add1 next-id))
  (element next-id c key #f '() (make-hasheq) (make-hasheq) (hasheq) (hasheq) (seteq*) '(measure paint style a11y)
           (size 0 0) (rect 0 0 0 0) #f #f #f (make-hasheq)))
(define (seteq*) '())

(define (set-element-maps! el style theme)
  (set-element-style-map! el style) (set-element-theme-map! el theme))

;; The constructor: keywords set properties, positional arguments are children (#f dropped), and a
;; non-element first argument sets the class's content property. It accepts exactly the class's
;; properties as keywords (plus #:key), so procedure-keywords lists them and Racket rejects any other
;; at the call; each value, or an observable's current value, is checked against its property's
;; contract, blaming the caller.
(define (element-constructor c)
  (define kws (sort (cons '#:key (for/list ([n (in-hash-keys (eclass-props c))]) (string->keyword (symbol->string n))))
                    keyword<?))
  (define (check! name v)
    (define p (class-prop c name))
    (define v* (if (obs? v) (obs-peek v) v))
    (unless (prop-accepts? p v*)
      (raise-argument-error (eclass-name c) (format "~a for #:~a" (contract-name (prop-contract p)) name) v*)))
  (define proc
    (make-keyword-procedure
     (lambda (kws vals . args)
       (define el (make-element c))
       (for ([k (in-list kws)] [v (in-list vals)])
         (define name (string->symbol (keyword->string k)))
         (cond
           [(eq? name 'key) (set-element-key! el v)]
           [(and (class-prop c name) (obs? v)) (check! name v) (bind-prop! el name v)]
           [(class-prop c name) (check! name v) (hash-set! (element-locals el) name v)]
           [else (raise-arguments-error (eclass-name c) (format "no property ~a" name))]))
       (define rest
         (cond
           [(and (pair? args) (not (element? (car args))) (car args) (eclass-content c))
            (check! (eclass-content c) (car args))
            (if (obs? (car args))
                (bind-prop! el (eclass-content c) (car args))
                (hash-set! (element-locals el) (eclass-content c) (car args)))
            (cdr args)]
           [else args]))
       (for ([ch (in-list rest)] #:when ch)
         (unless (element? ch) (raise-argument-error (eclass-name c) "element?" ch))
         (append-child! el ch))
       el)))
  (procedure-rename (procedure-reduce-keyword-arity proc (arity-at-least 0) '() kws) (eclass-name c)))

;; A property that follows an observable: its local value is the observable's, now and after
;; each change. Binding is one way, as in gui-easy: data flows down, and a control reports a change
;; through its callback without writing into the observable; the caller decides whether to store it.
;; The observer holds the element weakly and drops itself once the element is gone, so a dropped
;; element leaves nothing behind on a long-lived observable.
(define (bind-prop! el name o)
  (hash-set! (element-locals el) name (obs-peek o))
  (hash-set! (hash-ref! (element-data el) 'bindings make-hasheq) name o)
  (define wb (make-weak-box el))
  (obs-observe! o (lambda (v)
                    (define e (weak-box-value wb))
                    (if e (set-prop! e name v) obs-drop))))
(define (element-binding el name) (hash-ref (hash-ref (element-data el) 'bindings (hasheq)) name #f))
;; A control's own change to a property (a checkbox's checked?, a field's text): it takes effect when
;; the property is not bound to an observable (an uncontrolled control). A bound one shows what the
;; observable says, so the change shows once the caller's callback stores it.
(define (set-uncontrolled! el name v)
  (unless (element-binding el name) (set-prop! el name v)))

;; ---- values -----------------------------------------------------------------------------------------

(define (the-prop el name)
  (or (class-prop (element-class el) name)
      (raise-arguments-error 'prop-ref (format "~a has no property ~a" (eclass-name (element-class el)) name))))

(define none (string->uninterned-symbol "none"))
;; The value of property `name` and the level it came from.
(define (prop-level el name)
  (define p (the-prop el name))
  (define (try h) (hash-ref h name none))
  (let*-values ([(v lvl) (values (try (element-anims el)) 'animation)]
                [(v lvl) (if (eq? v none) (values (try (element-locals el)) 'local) (values v lvl))]
                [(v lvl) (if (eq? v none) (values (try (element-style-map el)) 'style) (values v lvl))]
                [(v lvl) (if (eq? v none) (values (try (element-theme-map el)) 'theme) (values v lvl))])
    (cond
      [(not (eq? v none)) (values v lvl)]
      [(and (prop-inherits? p) (element-parent el)) (values (prop-ref (element-parent el) name) 'inherited)]
      [(and (prop-inherits? p) (element-owner el) (hash-ref ((element-owner el) 'context) name #f))
       => (lambda (v) (values v 'inherited))]
      [else (values (prop-default p) 'default)])))
(define (prop-ref el name) (let-values ([(v lvl) (prop-level el name)]) v))

(define (changed! el p)
  (invalidate! el (prop-affects p))
  ;; inherited values, and enabled? and visible?, which hold for a whole subtree, reach the descendants
  (when (or (prop-inherits? p) (memq (prop-name p) '(enabled? visible?)))
    (for ([d (in-list (element-descendants el))]) (invalidate! d (prop-affects p)))))
(define (set-prop! el name v)
  (define p (the-prop el name))
  (unless (equal? (hash-ref (element-locals el) name none) v)
    (hash-set! (element-locals el) name v)
    (changed! el p)))
(define (clear-prop! el name)
  (define p (the-prop el name))
  (when (hash-has-key? (element-locals el) name)
    (hash-remove! (element-locals el) name)
    (changed! el p)))
;; An animation's value, or #f to end it.
(define (set-anim-prop! el name v)
  (define p (the-prop el name))
  (if v (hash-set! (element-anims el) name v) (hash-remove! (element-anims el) name))
  (changed! el p))

;; ---- the tree ---------------------------------------------------------------------------------------

(define (insert-child! parent child i)
  (when (element-parent child) (remove-child! (element-parent child) child))
  (define cs (element-children parent))
  (set-element-children! parent (append (take cs i) (list child) (drop cs i)))
  (set-element-parent! child parent)
  (for ([d (in-list (cons child (element-descendants child)))]) (invalidate! d '(measure paint style a11y)))
  (invalidate! parent '(measure a11y)))
(define (append-child! parent child) (insert-child! parent child (length (element-children parent))))
(define (remove-child! parent child)
  (invalidate! child '(paint))        ; where it was
  (set-element-children! parent (remq child (element-children parent)))
  (set-element-parent! child #f)
  (invalidate! parent '(measure a11y)))
(define (set-children! parent children)
  (for ([c (in-list (element-children parent))] #:unless (memq c children)) (remove-child! parent c))
  (for ([c (in-list children)] [i (in-naturals)])
    (unless (and (eq? (element-parent c) parent) (eq? (list-ref (element-children parent) i) c))
      (insert-child! parent c i))))

(define (element-ancestors el) (let loop ([p (element-parent el)]) (if p (cons p (loop (element-parent p))) '())))
(define (element-root el) (let loop ([e el]) (if (element-parent e) (loop (element-parent e)) e)))
(define (element-descendants el)
  (append* (for/list ([c (in-list (element-children el))]) (cons c (element-descendants c)))))
(define (element-absolute-bounds el)
  (define b (element-bounds el))
  (for/fold ([r b]) ([a (in-list (element-ancestors el))])
    (rect-translate r (rect-x (element-bounds a)) (rect-y (element-bounds a)))))

;; ---- states and flags -------------------------------------------------------------------------------

(define (has-state? el s) (and (memq s (element-states el)) #t))
(define (add-state! el s)
  (unless (has-state? el s) (set-element-states! el (cons s (element-states el))) (invalidate! el '(style paint a11y))))
(define (remove-state! el s)
  (when (has-state? el s) (set-element-states! el (remq s (element-states el))) (invalidate! el '(style paint a11y))))
(define (set-state! el s on?) (if on? (add-state! el s) (remove-state! el s)))

(define (flag? el f) (and (memq f (element-flags el)) #t))
(define (clear-flag! el f) (set-element-flags! el (remq f (element-flags el))))
;; Marks el for what changed. 'measure climbs to the root, so the next frame lays out the path to
;; it; every mark tells the root's owner, which schedules a frame and records damage for 'paint.
(define (invalidate! el kinds)
  (for ([k (in-list kinds)])
    (unless (flag? el k) (set-element-flags! el (cons k (element-flags el))))
    (when (memq k '(measure arrange))
      (set-element-intrinsic! el #f)
      (for ([a (in-list (element-ancestors el))])
        (set-element-intrinsic! a #f)
        (unless (flag? a 'measure) (set-element-flags! a (cons 'measure (element-flags a)))))))
  (define owner (element-owner (element-root el)))
  (when owner (owner 'invalidated el kinds)))

(define (element-visible? el) (and (prop-ref el 'visible?) #t))
;; Whether a panel lays el out among its children: a popup (its class's 'out-of-flow? entry) is
;; laid out at no size and shown above the tree instead.
(define (element-in-flow? el)
  (and (element-visible? el) (not (hash-ref (eclass-a11y (element-class el)) 'out-of-flow? #f))))
(define (element-enabled? el)
  (and (prop-ref el 'enabled?) (for/and ([a (in-list (element-ancestors el))]) (prop-ref a 'enabled?))))
(define (element-focusable? el)
  (define f (eclass-focusable? (element-class el)))
  (and (if (procedure? f) (f el) f) (element-enabled? el)
       (element-visible? el) (for/and ([a (in-list (element-ancestors el))]) (element-visible? a))))

;; The states a control theme's rules see: the element's own (hover, pressed, focused, ...), the
;; class's (a checkbox adds checked), and disabled when it or an ancestor is not enabled.
(define (element-style-states el)
  (append (element-states el) ((eclass-states (element-class el)) el)
          (if (element-enabled? el) '() '(disabled))))
