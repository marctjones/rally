#lang racket/base
;; button (layer 4; primitive): something a person presses. It owns the hover, pressed and focused
;; states, activation by a click, Space or Return, an optional on/off state, and a role; it draws its
;; element style's box and the focus ring, and lays its content out in a row inside the box. Its
;; content is any elements; a string (or a signal of one) becomes text drawn in the button's look.
;; Checkboxes, icon buttons, toggle buttons and a choice's face are buttons with another element
;; style, role and content (controls/simple.rkt, controls/icon-button.rkt, controls/choice.rkt).
;;
;;   (button "Save" #:action (lambda () ...) #:style-class 'accent)
;;   (button (image 'save #:look-from 'parent) "Save" #:action save!)
;;   (button #:style 'checkbox #:role 'checkbox #:toggle? #t #:checked? on #:on-change (lambda (on?) ...)
;;           (image draw-check-mark! #:look-from 'box) "Wrap lines")
;;
;; A toggle shows 'checked to its rules. Its checked? follows a signal it is given (one way: the
;; change is reported through on-change and shows when the caller stores it) or, given a plain
;; value, its own state. Neither on nor off is 'mixed, which a press turns on. action runs after the toggle, on every activation. Return presses a
;; button but not a toggle, so it still reaches a dialog's default action.
;; Given an action (action.rkt), a button is enabled while the action is, unless #:enabled? says
;; otherwise, and shows the action's title when it is given no content.
;; A standard editing command (#:edit) goes first to the element with the focus, which a press on the button takes
;; from it unless #:focus-on-press? is #f, as in a toolbar.
;; Semantics: the role given (default 'button), its content merged into it, so its text names it;
;; actions 'press, or 'toggle for a toggle.
(require "../base/contract.rkt" racket/list racket/math "../base/geom.rkt" "../tree/element.rkt" "../tree/semantics.rkt" "../tree/action.rkt" (only-in "../tree/paste-check.rkt" call-as-pressed) "../mechanisms/layout.rkt"
         "../runtime/element-services.rkt" "../mechanisms/input.rkt" "../runtime/behavior.rkt"
         "../paint-kit/base.rkt" "../tree/signal.rkt" (only-in "../mechanisms/menu-bar.rkt" menu-label-text) (only-in "../drawing/look.rkt" box-top) "text.rkt")
(provide (rename-out [make-button button]) button-type button-style-names
         (contract-out [button? (-> any/c boolean?)] [button-text (-> element? (or/c #f string?))]))

(define gap 6)

(define (in-row el) (filter element-in-flow? (element-children el)))
(define (box-h el) (look-ref (element-look el) 'control-height))
(define (pad-x el) (look-ref (element-look el) 'padding-x))

(define (row-size el)
  (define ss (map intrinsic-size (in-row el)))
  (values (+ (for/sum ([s (in-list ss)]) (size-w s)) (* gap (max 0 (sub1 (length ss)))))
          (for/fold ([m 0]) ([s (in-list ss)]) (max m (size-h s)))))

(define (intrinsic el)
  (define-values (w h) (row-size el))
  (define bh (box-h el))
  (define wide (+ w (* 2 (pad-x el))))
  ;; an icon alone is as wide as the button is high
  (size (if (for/or ([k (in-list (in-row el))]) (text? k)) wide (max wide bh))
        (max h bh)))

;; The row of children, centred in the box when the box is wider than they are; right to left, the
;; first child is at the right.
(define (layout el c)
  (define nat (intrinsic el))
  (define w (if (infinite? (constraints-max-w c)) (size-w nat) (max (constraints-min-w c) (min (constraints-max-w c) (size-w nat)))))
  (define h (if (infinite? (constraints-max-h c)) (size-h nat) (max (constraints-min-h c) (min (constraints-max-h c) (size-h nat)))))
  (define-values (rw rh) (row-size el))
  (define inner (- w (* 2 (pad-x el))))
  (define rtl? (eq? (property el 'direction) 'rtl))
  ;; room left over goes to the children that grow (a chooser's text), else centres the row
  (define spare (max 0 (- inner rw)))
  (define growing (filter (lambda (k) (> (property k 'grow) 0)) (in-row el)))
  (define weight (for/sum ([k (in-list growing)]) (property k 'grow)))
  (define start (+ (pad-x el)
                   (if (and (null? growing) (property el 'center?)) (floor (/ spare 2)) 0)))
  (for ([k (in-list (element-children el))] #:unless (element-in-flow? k))   ; a popup
    (layout-child! k (tight 0 0)) (place-child! k 0 0))
  (for/fold ([x start]) ([k (in-list (in-row el))])
    (define extra (if (memq k growing) (floor (* spare (/ (property k 'grow) weight))) 0))
    (define nat (size-w (intrinsic-size k)))
    (define s (layout-child! k (constraints (+ (if (memq k growing) nat 0) extra) (max 0 (- (+ (pad-x el) inner) x)) 0 h)))
    (define y (box-top h (size-h s)))
    (place-child! k (if rtl? (- w x (size-w s)) x) y)
    (+ x (size-w s) gap))
  (size w h))

;; The box, at the box height, or as high as what is in it, centred: the element style's background and border, and the focus ring around it.
(define (outline el w h)
  (define-values (rw rh) (row-size el))
  (define bh (min h (max (box-h el) rh)))
  (rect 0 (box-top h bh) w bh))
(define (paint el g w h)
  (define look (element-look el))
  (define box (outline el w h))
  (draw-box! g (rect-x box) (rect-y box) (rect-w box) (rect-h box) look)
  (when (focused? el) (draw-ring! g el (rect-x box) (rect-y box) (rect-w box) (rect-h box) look)))

(define (toggle! el)
  (define on? (not (eq? (property el 'checked?) #t)))      ; one that is mixed is turned on
  (set-uncontrolled! el 'checked? on?)
  (run-callback! el 'on-change on?))

(define (activate! el)
  (when (property el 'toggle?) (toggle! el))
  (define a (property el 'action))
  (define r (and (action? a) (action-edit a) (element-root-of el)))
  (if r (call-as-pressed el (lambda () (root-perform! r a))) (run-callback! el 'action)))

;; Return presses a button but not a toggle (a checkbox), so that it still reaches the dialog's default action, as on
;; every desktop system.
(define (on-event el e)
  (press-behavior el e (lambda () (activate! el)) #:return? (not (property el 'toggle?))))

;; The text of a button's labels, for its accessible name.
(define (button-text el)
  (define texts
    (for/list ([d (in-list (element-descendants el))]
               #:when (and (type-property (element-type d) 'text) (string? (property d 'text))
                           (not (string=? (property d 'text) ""))))
      (property d 'text)))
  (and (pair? texts) (apply string-append (add-between texts " "))))

(define-element button
  #:style-names (#:states (checked))
  #:properties (append look-properties
                  (properties [action #f #:event (lambda (el) #f) #:contract (or/c #f (takes/c (-> any)))]
                         [toggle? #f accessibility #:contract boolean?]
                         [checked? #f style paint accessibility #:contract (or/c boolean? 'mixed)]
                         [on-change #f #:event ((lambda (el on?) on?) checked?) #:contract (or/c #f (takes/c (-> boolean? any)))]
                         [focus-on-press? #t #:contract boolean?]
                         ;; #f: it never takes the focus, for a button whose work the keys do elsewhere
                         [tab-stop? #t #:contract boolean?]
                         [center? #t measure #:undescribed #:contract boolean?]
                         ;; for assistive technology: a value (a chooser's choice), whether it is
                         ;; expanded ('n/a when it opens nothing), and actions beyond its press: how a control made of a button
                         ;; describes itself, so in no description
                         [value #f accessibility #:undescribed #:contract (or/c #f string?)]
                         [expanded? 'n/a accessibility #:undescribed #:contract (or/c 'n/a boolean?)]
                         ;; pressing it opens a menu; expanded? then says whether that menu is open
                         [has-popup? #f accessibility #:contract boolean?]
                         [actions (hasheq) accessibility #:undescribed #:contract (hash/c symbol? (procedure-arity-includes/c 1) #:flat? #t)]))
  #:intrinsic intrinsic
  #:layout layout
  #:paint paint
  #:outline outline
  #:overflow ring-overflow
  ;; the button takes the pointer over its children too: a press on a button's label presses it
  #:hit (lambda (el x y) #t)
  #:on-event on-event
  #:cursor (lambda (el x y) 'default)   ; also in a text
  #:states (lambda (el) (if (and (property el 'toggle?) (property el 'checked?)) '(checked) '()))
  #:focusable? (lambda (el) (property el 'tab-stop?))
  #:role 'button
  #:semantics (lambda (el)
                (semantics #:role 'button
                           #:value (property el 'value)
                           #:states (append (if (property el 'has-popup?) '(has-popup) '()) (if (eq? (property el 'checked?) 'mixed) '(mixed) '())
                                            (case (property el 'expanded?) [(#t) '(expanded)] [(#f) '(collapsed)] [else '()]))
                           #:actions (for/fold ([h (hasheq (if (property el 'toggle?) 'toggle 'press)
                                                           (lambda (arg) (fire! el (make-pointer-event 'click))))])
                                               ([(k f) (in-hash (property el 'actions))])
                                       (hash-set h k (lambda (arg) (perform #:element el #:name k f arg))))))
  #:merge-children? #t)

;; The constructor: strings, and signals of strings, among the content become text in the button's
;; look; a button with text is at least 64 wide unless #:min-width says otherwise. An action's title is
;; the content when none is given, and its enabled? is the button's.
(define (keyword-value kws vals k) (for/first ([kw (in-list kws)] [v (in-list vals)] #:when (eq? kw k)) v))
(define (with-keyword kws vals k v)
  (define pairs (sort (cons (cons k v) (map cons kws vals)) keyword<? #:key car))
  (values (map car pairs) (map cdr pairs)))
(define-constructor make-button button-type '() '()
  (element-constructor-of 'button
      (make-keyword-procedure
       (lambda (kws0 vals0 . given)
         (define content0 (flatten given))
         (define act (let ([a (keyword-value kws0 vals0 '#:action)]) (and (action? a) a)))
         (define content (if (and act (not (ormap values content0))) (list (menu-label-text (action-title act))) content0))
         (define-values (kws vals)
           (if (and act (not (memq '#:enabled? kws0)))
               (with-keyword kws0 vals0 '#:enabled? (or (and (action-edit act) #t) (action-enabled? act)))
               (values kws0 vals0)))
         (define (texty? c) (or (string? c) (and (signal? c) (string? (signal-peek c)))))
         (define kids (for/list ([c (in-list content)]) (if (texty? c) (text c #:look-from 'parent) c)))
         (define el (keyword-apply button kws vals kids))
         (when (and (ormap texty? content) (not (memq '#:min-width kws))) (set-property! el 'min-width 64))
         el))
      button-type #:rest (flat-rec-contract button-content/c #f string? signal? element? (listof button-content/c))))