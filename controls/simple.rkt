#lang racket/base
;; The label, the push button and the checkbox as Rally elements (layer 4; design §6). Each
;; painter takes the look its control theme resolved (base.rkt) and draws with gfx.rkt only: no
;; colour, radius or font is named here, so light, dark and an application's restyling are rules.
;;
;;   (label "Name" #:style-class 'secondary)
;;   (button "Save" #:on-click (lambda (el e) ...) #:style-class 'accent)
;;   (checkbox "Wrap lines" #:checked? #t #:on-change (lambda (el on?) ...))
;;
;; States the rules see: hover, pressed, focused, disabled, and checked on a checkbox. A button
;; fires its click from the keyboard too (Space or Return while focused); a checkbox toggles on a
;; click or Space and then calls its on-change.
(require racket/contract/base racket/math "../geom.rkt" "../gfx.rkt" "../element.rkt" "../root.rkt" "../input.rkt"
         (only-in "../look.rkt" text-size fit-text focus-margin focus-width)
         "base.rkt")
(provide label label-class label?
         button button-class button?
         checkbox checkbox-class checkbox?
         draw-label* draw-button* draw-checkbox* draw-focus-ring* draw-box*)

(define (ceil x) (exact-ceiling x))
(define (font-of el) (hash-ref (element-look el) 'font))
(define (control-height el) (hash-ref (element-look el) 'control-height))

;; ---- shared parts -------------------------------------------------------------------------------

;; A box: the look's background and border, its radius.
(define (draw-box* g x y w h look)
  (define r (look-ref look 'radius 0))
  (define bg (look-ref look 'background)) (define line (look-ref look 'border))
  (when bg (if (> r 0) (fill-rounded-rect! g bg x y w h r) (fill-rect! g bg x y w h)))
  (when line
    (define bw (look-ref look 'border-width 1))
    (if (> r 0)
        (stroke-rounded-rect! g line bw (+ x 0.5) (+ y 0.5) (- w 1) (- h 1) r)
        (stroke-rect! g line bw (+ x 0.5) (+ y 0.5) (- w 1) (- h 1)))))

;; The keyboard focus ring: a 2 px ring in the look's focus colour, outside the box.
(define (draw-focus-ring* g x y w h look)
  (define off (+ 1 (/ focus-width 2)))
  (stroke-rounded-rect! g (look-ref look 'focus) focus-width (- x off) (- y off) (+ w (* 2 off)) (+ h (* 2 off))
                        (+ (look-ref look 'radius 0) off)))

(define (draw-text-in g s x y w h look #:center? [center? #f])
  (define font (look-ref look 'font))
  (define shown (fit-text g s (max 0 w) font))
  (define-values (tw th) (text-size g shown font))
  (draw-text! g shown (floor (if center? (+ x (/ (- w tw) 2)) x)) (floor (+ y (/ (- h th) 2)))
              font (look-ref look 'foreground)))

(define (focused? el) (and (has-state? el 'focused) (element-enabled? el)))

;; ---- label --------------------------------------------------------------------------------------

(define (draw-label* g w h s look) (draw-text-in g s 0 0 w h look))

(define-element label
  #:props (append look-props (props [text "" measure paint a11y #:contract string?]))
  #:content 'text
  #:intrinsic (lambda (el)
                (define-values (w h) (text-size (measure-gfx-for el) (prop-ref el 'text) (font-of el)))
                (size (max 1 (ceil w)) (+ (ceil h) 2)))
  #:paint (lambda (el g w h) (draw-label* g w h (prop-ref el 'text) (element-look el)))
  ;; the pointer goes to what is under a label, unless the label has a menu or a tooltip of its own
  #:hit (lambda (el x y) (and (or (prop-ref el 'context-menu) (prop-ref el 'tooltip)) #t))
  #:role 'label)

;; ---- push button --------------------------------------------------------------------------------

(define button-pad-x 14)

(define (draw-button* g w h s look #:focused? [focused? #f])
  (define box-height (look-ref look 'control-height 22))
  (define bx focus-margin) (define bw (- w (* 2 focus-margin)))
  (define by (floor (/ (- h box-height) 2)))
  (draw-box* g bx by bw box-height look)
  (draw-text-in g s (+ bx button-pad-x) by (- bw (* 2 button-pad-x)) box-height look #:center? #t)
  (when focused? (draw-focus-ring* g bx by bw box-height look)))

(define (activation-key? e) (and (eq? (ev-type e) 'key-down) (member (ev-key e) '(#\space enter))))

(define-element button
  #:props (append look-props (props [text "" measure paint a11y #:contract string?]))
  #:content 'text
  #:intrinsic (lambda (el)
                (define-values (tw th) (text-size (measure-gfx-for el) (prop-ref el 'text) (font-of el)))
                (size (max 64 (+ (ceil tw) (* 2 button-pad-x) (* 2 focus-margin)))
                      (+ (control-height el) (* 2 focus-margin))))
  #:paint (lambda (el g w h) (draw-button* g w h (prop-ref el 'text) (element-look el) #:focused? (focused? el)))
  #:on-event (lambda (el e)
               (cond [(activation-key? e) (fire! el (make-ev 'click)) #t]
                     [else #f]))
  #:focusable? #t
  #:role 'button
  #:a11y (hasheq 'actions (lambda (el) (hasheq 'press (lambda (el arg) (fire! el (make-ev 'click)))))))

;; ---- checkbox -----------------------------------------------------------------------------------

(define check-size 14)
(define check-gap 6)

;; box-look: the 'box part's look; look: the label's.
(define (draw-checkbox* g w h s checked? look box-look #:focused? [focused? #f])
  (define x focus-margin) (define y (floor (/ (- h check-size) 2)))
  (draw-box* g x y check-size check-size box-look)
  (when checked?
    ;; the check: two strokes in the box part's foreground
    (define ink (look-ref box-look 'foreground))
    (gfx-set-smoothing! g 'smoothed)
    (stroke-line! g ink 2 (+ x 3) (+ y 7) (+ x 6) (+ y 10))
    (stroke-line! g ink 2 (+ x 6) (+ y 10) (+ x 11) (+ y 4))
    (gfx-set-smoothing! g 'aligned))
  (define tx (+ x check-size check-gap))
  (draw-text-in g s tx 0 (- w tx) h look)
  (when focused? (draw-focus-ring* g x y check-size check-size box-look)))

(define (toggle! el)
  (define on? (not (prop-ref el 'checked?)))
  (set-uncontrolled! el 'checked? on?)
  (define f (prop-ref el 'on-change))
  (when f (f on?)))

(define-element checkbox
  #:props (append look-props (props [text "" measure paint a11y #:contract string?] [checked? #f style paint a11y #:contract boolean?] [on-change #f #:contract (callback/c 1)]))
  #:content 'text
  #:intrinsic (lambda (el)
                (define-values (tw th) (text-size (measure-gfx-for el) (prop-ref el 'text) (font-of el)))
                (size (+ focus-margin check-size check-gap (ceil tw) 1)
                      (max (+ check-size (* 2 focus-margin)) (+ (ceil th) 4))))
  #:paint (lambda (el g w h)
            (draw-checkbox* g w h (prop-ref el 'text) (prop-ref el 'checked?)
                            (element-look el) (element-look el 'box) #:focused? (focused? el)))
  #:on-event (lambda (el e)
               (case (ev-type e)
                 [(click) (toggle! el) #f]                     ; the on-click handler still sees it
                 [(key-down) (cond [(eqv? (ev-key e) #\space) (fire! el (make-ev 'click)) #t] [else #f])]
                 [else #f]))
  #:states (lambda (el) (if (prop-ref el 'checked?) '(checked) '()))
  #:focusable? #t
  #:role 'checkbox
  #:a11y (hasheq 'actions (lambda (el) (hasheq 'toggle (lambda (el arg) (fire! el (make-ev 'click)))))))
