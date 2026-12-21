#lang racket/base
;; pressable (layer 4; primitive): what makes something a button. It owns the hover, pressed and
;; focused states, activation by a click, Space or Return, an optional on/off state, and a role; it
;; draws its control theme's box and the focus ring, and lays its children out in a row inside the
;; box. Buttons, icon buttons, checkboxes, toggle buttons and a chooser's face are pressables with a
;; control theme, a role and different children (controls/simple.rkt, controls/icon-button.rkt).
;;
;;   (pressable #:control 'button #:role 'button #:on-press (lambda () ...)
;;              (label "Save" #:look-from 'parent))
;;   (pressable #:control 'checkbox #:role 'checkbox #:toggle? #t #:checked? on #:on-change (lambda (on?) ...)
;;              (graphic draw-check-mark #:look-from 'box) (label "Wrap" #:look-from 'parent))
;;
;; A toggle shows 'checked to its rules. Its checked? follows a signal it is given (one way:
;; the change is reported through on-change and shows when the caller stores it) or, given a plain
;; value, its own state. on-press runs after the toggle, on every activation.
;; Accessibility: the role given (default 'button), named by its 'name or the text of its labels,
;; which are not nodes of their own; actions 'press, or 'toggle for a toggle.
(require racket/contract/base racket/list racket/math "../geom.rkt" "../element.rkt" "../layout.rkt"
         "../root.rkt" "../input.rkt" (only-in "../look.rkt" focus-margin)
         "../controls/base.rkt")
(provide pressable pressable-class pressable? pressable-text)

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
  (define rtl? (eq? (prop-ref el 'direction) 'rtl))
  ;; room left over goes to the children that grow (a chooser's text), else centres the row
  (define spare (max 0 (- inner rw)))
  (define growing (filter (lambda (k) (> (prop-ref k 'grow) 0)) (in-row el)))
  (define weight (for/sum ([k (in-list growing)]) (prop-ref k 'grow)))
  (define start (+ focus-margin (pad-x el)
                   (if (and (null? growing) (prop-ref el 'center?)) (floor (/ spare 2)) 0)))
  (for ([k (in-list (element-children el))] #:unless (element-in-flow? k))   ; a popup
    (layout-child! k (tight 0 0)) (place-child! k 0 0))
  (for/fold ([x start]) ([k (in-list (in-row el))])
    (define extra (if (memq k growing) (floor (* spare (/ (prop-ref k 'grow) weight))) 0))
    (define nat (size-w (intrinsic-size k)))
    (define s (layout-child! k (bc (+ (if (memq k growing) nat 0) extra) (max 0 (- (+ focus-margin (pad-x el) inner) x)) 0 h)))
    (define y (floor (/ (- h (size-h s)) 2)))
    (place-child! k (if rtl? (- w x (size-w s)) x) y)
    (+ x (size-w s) gap))
  (size w h))

;; The box: the control theme's background and border at the box height, centred; the focus ring
;; around it.
(define (paint el g w h)
  (define look (element-look el))
  (define bh (box-h el))
  (define by (floor (/ (- h bh) 2)))
  (draw-box* g focus-margin by (- w (* 2 focus-margin)) bh look)
  (when (focused? el) (draw-focus-ring* g focus-margin by (- w (* 2 focus-margin)) bh look)))

(define (toggle! el)
  (define on? (not (prop-ref el 'checked?)))
  (set-uncontrolled! el 'checked? on?)
  (define f (prop-ref el 'on-change))
  (when f (f on?)))

(define (activate! el)
  (when (prop-ref el 'toggle?) (toggle! el))
  (define f (prop-ref el 'on-press))
  (when f (f)))

(define (on-event el e)
  (case (ev-type e)
    [(click) (activate! el) #f]                                ; an on-click handler still sees it
    [(key-down)
     ;; Space presses anything; Return presses a button but not a toggle (a checkbox), so Return
     ;; still reaches the dialog's default action, as on every desktop system
     (cond [(or (eqv? (ev-key e) #\space) (and (eq? (ev-key e) 'enter) (not (prop-ref el 'toggle?))))
            (fire! el (make-ev 'click)) #t]
           [else #f])]
    [else #f]))

;; The text of a pressable's labels, for its accessible name.
(define (pressable-text el)
  (define texts
    (for/list ([d (in-list (element-descendants el))]
               #:when (and (class-prop (element-class d) 'text) (string? (prop-ref d 'text))
                           (not (string=? (prop-ref d 'text) ""))))
      (prop-ref d 'text)))
  (and (pair? texts) (apply string-append (add-between texts " "))))

(define-element pressable
  #:props (append look-props
                  (props [on-press #f #:contract (callback/c 0)]
                         [toggle? #f a11y #:contract boolean?]
                         [checked? #f style paint a11y #:contract boolean?]
                         [on-change #f #:contract (callback/c 1)]
                         [center? #t measure #:contract boolean?]
                         ;; for assistive technology: a value (a chooser's choice), whether it is
                         ;; expanded ('n/a when it opens nothing), and actions beyond its press
                         [value #f a11y #:contract (or/c #f string?)]
                         [expanded? 'n/a a11y #:contract (or/c 'n/a boolean?)]
                         [actions (hasheq) a11y #:contract (hash/c symbol? (procedure-arity-includes/c 1) #:flat? #t)]))
  #:intrinsic intrinsic
  #:layout layout
  #:paint paint
  ;; the pressable takes the pointer over its children too: a press on a button's label presses it
  #:hit (lambda (el x y) #t)
  #:on-event on-event
  #:states (lambda (el) (if (and (prop-ref el 'toggle?) (prop-ref el 'checked?)) '(checked) '()))
  #:focusable? #t
  #:role 'button
  #:a11y (hasheq 'name pressable-text
                 'presentational-children? #t
                 'value (lambda (el) (prop-ref el 'value))
                 'states (lambda (el) (case (prop-ref el 'expanded?) [(#t) '(expanded)] [(#f) '(collapsed)] [else '()]))
                 'actions (lambda (el)
                            (for/fold ([h (hasheq (if (prop-ref el 'toggle?) 'toggle 'press)
                                                  (lambda (el arg) (fire! el (make-ev 'click))))])
                                      ([(k f) (in-hash (prop-ref el 'actions))])
                              (hash-set h k (lambda (el arg) (f arg)))))))
