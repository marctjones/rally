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
;;           (image draw-check-mark #:look-from 'box) "Wrap lines")
;;
;; A toggle shows 'checked to its rules. Its checked? follows a signal it is given (one way: the
;; change is reported through on-change and shows when the caller stores it) or, given a plain
;; value, its own state. action runs after the toggle, on every activation. Return presses a
;; button but not a toggle, so it still reaches a dialog's default action.
;; Accessibility: the role given (default 'button), named by its 'name or the text of its content,
;; which is not a node of its own; actions 'press, or 'toggle for a toggle.
(require racket/contract/base racket/list racket/math "../geom.rkt" "../element.rkt" "../layout.rkt"
         "../root.rkt" "../input.rkt" (only-in "../look.rkt" focus-margin)
         "../controls/base.rkt" "../signal.rkt" "text.rkt")
(provide (rename-out [make-button button]) button-type button? button-text)

(define gap 6)

(define (in-row el) (filter element-in-flow? (element-children el)))
(define (box-h el) (look-ref (element-look el) 'control-height 24))
(define (pad-x el) (look-ref (element-look el) 'padding-x 0))

(define (row-size el)
  (define ss (map intrinsic-size (in-row el)))
  (values (+ (for/sum ([s (in-list ss)]) (size-w s)) (* gap (max 0 (sub1 (length ss)))))
          (for/fold ([m 0]) ([s (in-list ss)]) (max m (size-h s)))))

(define (intrinsic el)
  (define-values (w h) (row-size el))
  (size (+ w (* 2 (pad-x el)) (* 2 focus-margin)) (+ (max h (box-h el)) (* 2 focus-margin))))

;; The row of children, centred in the box when the box is wider than they are; right to left, the
;; first child is at the right.
(define (layout el c)
  (define nat (intrinsic el))
  (define w (if (infinite? (bc-max-w c)) (size-w nat) (max (bc-min-w c) (min (bc-max-w c) (size-w nat)))))
  (define h (if (infinite? (bc-max-h c)) (size-h nat) (max (bc-min-h c) (min (bc-max-h c) (size-h nat)))))
  (define-values (rw rh) (row-size el))
  (define inner (- w (* 2 focus-margin) (* 2 (pad-x el))))
  (define rtl? (eq? (property el 'direction) 'rtl))
  ;; room left over goes to the children that grow (a chooser's text), else centres the row
  (define spare (max 0 (- inner rw)))
  (define growing (filter (lambda (k) (> (property k 'grow) 0)) (in-row el)))
  (define weight (for/sum ([k (in-list growing)]) (property k 'grow)))
  (define start (+ focus-margin (pad-x el)
                   (if (and (null? growing) (property el 'center?)) (floor (/ spare 2)) 0)))
  (for ([k (in-list (element-children el))] #:unless (element-in-flow? k))   ; a popup
    (layout-child! k (tight 0 0)) (place-child! k 0 0))
  (for/fold ([x start]) ([k (in-list (in-row el))])
    (define extra (if (memq k growing) (floor (* spare (/ (property k 'grow) weight))) 0))
    (define nat (size-w (intrinsic-size k)))
    (define s (layout-child! k (bc (+ (if (memq k growing) nat 0) extra) (max 0 (- (+ focus-margin (pad-x el) inner) x)) 0 h)))
    (define y (floor (/ (- h (size-h s)) 2)))
    (place-child! k (if rtl? (- w x (size-w s)) x) y)
    (+ x (size-w s) gap))
  (size w h))

;; The box: the element style's background and border at the box height, centred; the focus ring
;; around it.
(define (paint el g w h)
  (define look (element-look el))
  (define bh (box-h el))
  (define by (floor (/ (- h bh) 2)))
  (draw-box* g focus-margin by (- w (* 2 focus-margin)) bh look)
  (when (focused? el) (draw-focus-ring* g focus-margin by (- w (* 2 focus-margin)) bh look)))

(define (toggle! el)
  (define on? (not (property el 'checked?)))
  (set-uncontrolled! el 'checked? on?)
  (define f (property el 'on-change))
  (when f (f on?)))

(define (activate! el)
  (when (property el 'toggle?) (toggle! el))
  (define f (property el 'action))
  (when f (f)))

(define (on-event el e)
  (case (event-type e)
    [(click) (activate! el) #f]                                ; an on-click handler still sees it
    [(key-down)
     ;; Space presses anything; Return presses a button but not a toggle (a checkbox), so Return
     ;; still reaches the dialog's default action, as on every desktop system
     (cond [(or (eqv? (key-event-key e) #\space) (and (eq? (key-event-key e) 'enter) (not (property el 'toggle?))))
            (fire! el (make-pointer-event 'click)) #t]
           [else #f])]
    [else #f]))

;; The text of a button's labels, for its accessible name.
(define (button-text el)
  (define texts
    (for/list ([d (in-list (element-descendants el))]
               #:when (and (type-property (element-type d) 'text) (string? (property d 'text))
                           (not (string=? (property d 'text) ""))))
      (property d 'text)))
  (and (pair? texts) (apply string-append (add-between texts " "))))

(define-element button
  #:properties (append look-properties
                  (properties [action #f #:contract (callback/c 0)]
                         [toggle? #f accessibility #:contract boolean?]
                         [checked? #f style paint accessibility #:contract boolean?]
                         [on-change #f #:contract (callback/c 1)]
                         [center? #t measure #:contract boolean?]
                         ;; for assistive technology: a value (a chooser's choice), whether it is
                         ;; expanded ('n/a when it opens nothing), and actions beyond its press
                         [value #f accessibility #:contract (or/c #f string?)]
                         [expanded? 'n/a accessibility #:contract (or/c 'n/a boolean?)]
                         [actions (hasheq) accessibility #:contract (hash/c symbol? (procedure-arity-includes/c 1) #:flat? #t)]))
  #:intrinsic intrinsic
  #:layout layout
  #:paint paint
  ;; the button takes the pointer over its children too: a press on a button's label presses it
  #:hit (lambda (el x y) #t)
  #:on-event on-event
  #:states (lambda (el) (if (and (property el 'toggle?) (property el 'checked?)) '(checked) '()))
  #:focusable? #t
  #:role 'button
  #:accessibility (hasheq 'name button-text
                 'presentational-children? #t
                 'value (lambda (el) (property el 'value))
                 'states (lambda (el) (case (property el 'expanded?) [(#t) '(expanded)] [(#f) '(collapsed)] [else '()]))
                 'actions (lambda (el)
                            (for/fold ([h (hasheq (if (property el 'toggle?) 'toggle 'press)
                                                  (lambda (el arg) (fire! el (make-pointer-event 'click))))])
                                      ([(k f) (in-hash (property el 'actions))])
                              (hash-set h k (lambda (el arg) (f arg)))))))

;; The constructor: strings, and signals of strings, among the content become text in the button's
;; look; a button with text is at least 64 wide unless #:min-width says otherwise.
(define make-button
  (let-values ([(req all) (procedure-keywords button)])
    (procedure-rename
     (procedure-reduce-keyword-arity
      (make-keyword-procedure
       (lambda (kws vals . content)
         (define (texty? c) (or (string? c) (and (signal? c) (string? (signal-ref c)))))
         (define kids (for/list ([c (in-list content)]) (if (texty? c) (text c #:look-from 'parent) c)))
         (define el (keyword-apply button kws vals kids))
         (when (and (ormap texty? content) (not (memq '#:min-width kws))) (set-property! el 'min-width 64))
         el))
      (arity-at-least 0) '() all)
     'button)))
