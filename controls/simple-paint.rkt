#lang racket/base
;; The label's, the push button's and the checkbox's pure parts: each a painter, draw-<name> g w h
;; ... st, and a size, <name>-size. racket/draw only, so both hosting modes share them: the
;; racket/gui control% (../host/gui/simple.rkt) and the element (simple.rkt here).
(require racket/contract/base racket/math (only-in racket/class is-a?/c) (only-in racket/draw dc<%> font%)
         "../gfx.rkt" "../look.rkt")
(define surface/c (or/c gfx? (is-a?/c dc<%>)))
(provide
 (contract-out
  [draw-label (->* (surface/c real? real? string? cstate?) (#:font (is-a?/c font%) #:role symbol?) any)]
  [draw-button (->* (surface/c real? real? string? cstate?) (#:default? any/c) any)]
  [draw-checkbox (-> surface/c real? real? string? any/c cstate? any)]
  [label-size (-> string? (is-a?/c font%) (values real? real?))]
  [button-size (-> string? (values real? real?))]
  [checkbox-size (-> string? (values real? real?))]
  [checkbox-box (-> real? real? (values real? real? real?))]
  [button-pad-x real?] [check-size real?] [check-gap real?]))

(define (ceil x) (exact-ceiling x))

;; ---- label --------------------------------------------------------------------------------------

;; role: 'text, or 'text-2 for quiet text beside a control. Too wide: shortened with "…".
(define (label-size s font)
  (define-values (w h) (text-size (measure-gfx) s font))
  (values (max 1 (ceil w)) (+ (ceil h) 2)))

(define (draw-label g0 w h s st #:font [font control-font] #:role [role 'text])
  (define g (->gfx g0))
  (define shown (fit-text g s w font))
  (define-values (tw th) (text-size g shown font))
  (draw-text! g shown 0 (floor (/ (- h th) 2)) font (text-ink st role)))


;; ---- push button --------------------------------------------------------------------------------

(define button-pad-x 14)
(define (button-size s)
  (define-values (tw th) (text-size (measure-gfx) s control-font))
  (values (max 64 (+ (ceil tw) (* 2 button-pad-x) (* 2 focus-margin)))
          (+ box-height (* 2 focus-margin))))

;; default?: the window's default button (Return presses it), drawn in the accent.
(define (draw-button g0 w h s st #:default? [default? #f])
  (define g (->gfx g0))
  (define bx focus-margin) (define bw (- w (* 2 focus-margin)))
  (define by (floor (/ (- h box-height) 2)))
  (define on? (cstate-enabled? st))
  (define pressed? (and on? (cstate-pressed? st)))
  (define hover? (and on? (cstate-hover? st)))
  (define-values (fill line text-role)
    (cond [(and default? on?) (values (if pressed? 'success 'accent) (if pressed? 'success 'accent) 'surface)]
          [(not on?) (values 'line-highlight 'stroke 'text-disabled)]
          [pressed? (values 'stroke 'text-2 'text)]
          [hover? (values 'line-highlight 'text-2 'text)]
          [else (values 'surface 'stroke 'text)]))
  (draw-box! g bx by bw box-height #:fill fill #:line line #:radius radius-md)
  (define shown (fit-text g s (- bw (* 2 button-pad-x)) control-font))
  (define-values (tw th) (text-size g shown control-font))
  (draw-text! g shown (floor (+ bx (/ (- bw tw) 2))) (floor (+ by (/ (- box-height th) 2)))
              control-font (ink text-role))
  (when (and on? (cstate-focused? st)) (draw-focus-ring! g bx by bw box-height #:radius radius-md)))


;; ---- checkbox -----------------------------------------------------------------------------------

(define check-size 14)
(define check-gap 6)
(define (checkbox-size s)
  (define-values (tw th) (text-size (measure-gfx) s control-font))
  (values (+ focus-margin check-size check-gap (ceil tw) 1)
          (max (+ check-size (* 2 focus-margin)) (+ (ceil th) 4))))

;; The box's rectangle in a w x h checkbox, as (values x y size).
(define (checkbox-box w h) (values focus-margin (floor (/ (- h check-size) 2)) check-size))

(define (draw-checkbox g0 w h s checked? st)
  (define g (->gfx g0))
  (define-values (x y size) (checkbox-box w h))
  (define on? (cstate-enabled? st))
  (define pressed? (and on? (cstate-pressed? st)))
  (define hover? (and on? (cstate-hover? st)))
  (cond
    [checked?
     (define fill (cond [(not on?) 'text-disabled] [pressed? 'success] [else 'accent]))
     (draw-box! g x y size size #:fill fill #:line fill #:radius radius-sm)
     ;; the check: two strokes in the box's ground color
     (gfx-set-smoothing! g 'smoothed)
     (stroke-line! g (ink 'surface) 2 (+ x 3) (+ y 7) (+ x 6) (+ y 10))
     (stroke-line! g (ink 'surface) 2 (+ x 6) (+ y 10) (+ x 11) (+ y 4))
     (gfx-set-smoothing! g 'aligned)]
    [else
     (draw-box! g x y size size #:fill (if pressed? 'line-highlight (if on? 'surface 'line-highlight))
                #:line (cond [(not on?) 'stroke] [hover? 'accent] [else 'text-2]) #:radius radius-sm)])
  (define tx (+ x size check-gap))
  (define shown (fit-text g s (- w tx) control-font))
  (define-values (tw th) (text-size g shown control-font))
  (draw-text! g shown tx (floor (/ (- h th) 2)) control-font (text-ink st))
  (when (and on? (cstate-focused? st)) (draw-focus-ring! g x y size size #:radius radius-sm)))

