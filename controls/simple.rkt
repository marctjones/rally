#lang racket/base
;; Checkboxes, switches and radio buttons (layer 4): functions over the button primitive, with no event handler of
;; their own. The text and button primitives are re-exported here.
;;
;;   (button "Save" #:action (lambda () ...) #:style-class 'accent)
;;   (checkbox "Wrap lines" #:checked? wrap #:on-change (lambda (on?) (signal-set! wrap on?)))
;;   (switch "Dark" #:checked? dark? #:on-change (lambda (on?) (signal-set! dark? on?)))    a setting, on or off at once
;;   (radio-group '("Small" "Medium" "Large") #:name "Size" #:selection size #:on-change (lambda (i) (signal-set! size i)))
;;
;; A radio group takes a choice's keywords (controls/choice.rkt) and shows every choice: one stop in the Tab order, at
;; the chosen one, where the arrows choose (root.rkt, for the role 'radio-group). It is a stack, and takes its keywords.
;; Each of the others accepts, besides its own keywords, every keyword of a button (#:name, #:enabled?,
;; #:tooltip, #:style-class, #:grow ...). The element styles 'checkbox, 'switch and 'radio-button style them.
(require racket/contract/base "../geom.rkt" "../gfx.rkt" "../signal.rkt" "../layout.rkt" "../private/element.rkt" "../elements/text.rkt"
         "../elements/button.rkt" "../elements/image.rkt" "../moving.rkt" "base.rkt")
(provide text text-type text? draw-text*
         button button? checkbox switch radio-group draw-focus-ring* draw-box*
         (contract-out
          [checkbox? (-> any/c boolean?)]
          [switch? (-> any/c boolean?)]
          [radio-group? (-> any/c boolean?)]
          [radio-group-selection (-> radio-group? (or/c #f exact-nonnegative-integer?))]
          [draw-switch-mark (-> gfx? real? real? (and/c hash? immutable?) #:on real? #:from-end? any/c any)]
          [draw-radio-mark (-> gfx? real? real? (and/c hash? immutable?) #:checked? any/c any)]
          [draw-check-mark (-> gfx? real? real? (and/c hash? immutable?) #:checked? any/c any)]))

;; ---- checkbox -------------------------------------------------------------------------------------

(define check-size 14)

;; The checkbox's mark: its box, and the check when the checkbox is checked. Drawn in the checkbox's
;; 'box part, whose rules see the checkbox's states.
(define (draw-check-mark g w h look #:checked? checked?)
  (draw-box* g 0 0 w h look)
  (when checked?
    (define ink (look-ref look 'foreground))
    (gfx-set-smoothing! g 'smoothed)
    (stroke-line! g ink 2 3 7 6 10)
    (stroke-line! g ink 2 6 10 11 4)
    (gfx-set-smoothing! g 'aligned)))

;; A toggle: a mark that reads its button's state when it draws, and a label. draw: (g w h look el mark) -> any, where
;; mark is the element that draws
(define (toggle pass style mark-w mark-h draw label)
  (define mark (canvas (lambda (g w h look) (draw g w h look el mark)) #:width mark-w #:height mark-h #:look-from 'box))
  (define el (pass button #:style style #:min-width 0 #:role style #:toggle? #t #:center? #f mark label))
  el)
;; A round mark of diameter d about (x, y), at fractions of a pixel: it moves and grows.
(define (dot! g colour x y d)
  (when (and colour (> d 0))
    (gfx-set-smoothing! g 'smoothed)
    (fill-rounded-rect! g colour (- x (/ d 2)) (- y (/ d 2)) d d (/ d 2))
    (gfx-set-smoothing! g 'aligned)))
(define ((styled? style) v) (and (button? v) (eq? (property v 'style) style)))

(define checkbox
  (control-procedure 'checkbox button-type '()
    (lambda (opts pass content)
      (toggle pass 'checkbox check-size check-size
              (lambda (g w h look el mark) (draw-check-mark g w h look #:checked? (property el 'checked?))) content))))
(define checkbox? (styled? 'checkbox))

;; ---- switch ---------------------------------------------------------------------------------------

(define-values (switch-w switch-h) (values 30 16))
;; A pill with a knob: on says how far the knob is from the start, where it is off (0), to the end (1), or a little
;; past them, where a transition's curve goes. The look's 'size is the knob's.
(define (draw-switch-mark g w h look #:on on #:from-end? from-end?)
  (define r (/ h 2))
  (draw-box* g 0 0 w h (hash-set look 'radius r))
  (dot! g (look-ref look 'foreground) (+ r (* (if from-end? (- 1 on) on) (- w h))) r (look-ref look 'size (- h 8))))
(define switch
  (control-procedure 'switch button-type '()
    (lambda (opts pass content)
      (toggle pass 'switch switch-w switch-h
              (lambda (g w h look el mark)
                (draw-switch-mark g w h look #:on (motion-value el 'position (if (property el 'checked?) 1 0) #:part 'box #:draws mark)
                                  #:from-end? (eq? (property el 'direction) 'rtl))) content))))
(define switch? (styled? 'switch))

;; ---- radio buttons --------------------------------------------------------------------------------

;; The look's 'size is the dot's, 0 while the button is not chosen.
(define (draw-radio-mark g w h look #:checked? checked?)
  (draw-box* g 0 0 w h (hash-set look 'radius (/ w 2)))
  (dot! g (look-ref look 'foreground) (/ w 2) (/ h 2) (look-ref look 'size (if checked? (- w 8) 0))))

;; Calls a button's constructor with these two more keywords.
(define (passing-with #:checked? checked? #:on-change on-change)
  (make-keyword-procedure
   (lambda (ks vs ctor . xs)
     (keyword-apply ctor #:checked? checked? #:on-change on-change ks vs xs))))

(define radio-group
  (control-procedure 'radio-group stack-type
    (properties [selection 0 #:contract (or/c #f exact-nonnegative-integer?)]
                [on-change #f #:contract (or/c #f (takes/c (-> exact-nonnegative-integer? any)))])
    (lambda (opts pass choices)
      (define given (hash-ref opts '#:selection 0))
      (define current (if (signal? given) given (signal given)))
      (define on-change (hash-ref opts '#:on-change #f))
      ;; pressing the chosen one changes nothing, so its own report that it is now off is not passed on
      (define (choose! i on?)
        (when on?
          (unless (signal? given) (signal-set! current i))
          (when on-change (on-change i))))
      (define el
        (apply pass stack #:role 'radio-group #:roving 'vertical #:align 'start
               (for/list ([c (in-list choices)] [i (in-naturals)])
                 (toggle (passing-with #:checked? (signal-map (lambda (s) (eqv? s i)) current)
                                      #:on-change (lambda (on?) (choose! i on?)))
                         'radio-button check-size check-size
                         (lambda (g w h look el mark) (draw-radio-mark g w h look #:checked? (property el 'checked?))) c))))
      (hash-set! (element-data el) 'radio-selection current)
      el)))
(define (radio-group? v) (and (element? v) (hash-ref (element-data v) 'radio-selection #f) #t))
(define (radio-group-selection g) (signal-ref (hash-ref (element-data g) 'radio-selection)))
