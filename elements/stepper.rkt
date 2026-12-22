#lang racket/base
;; stepper (layer 4; primitive, rally #212): two small buttons, one above the other, that step something up or down: beside a
;; number field (controls/number-field.rkt), or alone. A press steps at once, and again and again while it is held.
;;
;;   (stepper #:on-step (lambda (by) (signal-update! n (lambda (v) (+ v by)))))      ; by is 1 or -1
;;
;; It takes no focus and assistive technology is not told of it: what it steps has the keys and the actions for that.
;; #:up? and #:down? say whether there is anywhere to go. The element style 'stepper has the box, and the parts half,
;; over, held and disabled for how a half looks.
(require racket/contract/base "../geom.rkt" "../gfx.rkt" "../icon.rkt" "../private/element.rkt" "../input.rkt" "../behavior.rkt"
         "../semantics.rkt" (only-in "../look.rkt" focus-margin) "../controls/base.rkt")
(provide stepper stepper-type (contract-out [stepper? (-> any/c boolean?)]))

(define width 18)
(define (half-at el y) (if (< y (/ (rect-h (element-bounds el)) 2)) 'up 'down))
(define (half-enabled? el half) (and (element-enabled? el) (property el (if (eq? half 'up) 'up? 'down?))))

(define (paint el g w h)
  (define look (element-look el))
  (define y0 focus-margin) (define bh (- h (* 2 focus-margin))) (define mid (floor (/ h 2)))
  (draw-box* g 0 y0 w bh look)
  (for ([half (in-list '(up down))] [y (in-list (list y0 mid))] [half-h (in-list (list (- mid y0) (- (+ y0 bh) mid)))])
    (define on? (half-enabled? el half))
    (define over? (and on? (eq? half (element-datum el 'over #f))))
    (define part (element-look el (cond [(not on?) 'disabled]
                                        [(and over? (has-state? el 'pressed)) 'held]
                                        [over? 'over]
                                        [else 'half])))
    (define bg (look-ref part 'background))
    (when bg (fill-rounded-rect! g bg 1 (+ y 1) (- w 2) (- half-h 2) (max 0.01 (- (look-ref look 'radius 0) 1))))
    (draw-icon! g (if (eq? half 'up) 'chevron-up 'chevron-down) (/ (- w 10) 2) (+ y (floor (/ (- half-h 10) 2))) 10
                (look-ref part 'foreground))))

(define (on-event el e)
  (define (over! half)
    (unless (eq? half (element-datum el 'over #f)) (hash-set! (element-data el) 'over half) (invalidate! el '(paint))))
  (case (event-type e)
    [(pointer-down) (over! (half-at el (event-y e)))]
    [(pointer-move) (over! (and (has-state? el 'hover) (half-at el (event-y e))))]   ; a press is followed outside it too
    [(pointer-leave) (over! #f)])
  (hold-behavior el e
    (lambda ()
      (define half (element-datum el 'over #f))
      (when (and half (half-enabled? el half)) (run-callback! el 'on-step (if (eq? half 'up) 1 -1))))))

(define-element stepper
  #:properties (append look-properties
                       (properties [on-step #f #:contract (or/c #f (takes/c (-> (or/c 1 -1) any)))]
                                   [up? #t paint #:contract boolean?] [down? #t paint #:contract boolean?]))
  #:intrinsic (lambda (el) (size width (+ (look-ref (element-look el) 'control-height 24) (* 2 focus-margin))))
  #:paint paint
  #:on-event on-event
  #:cursor (lambda (el x y) 'default)
  #:role 'generic-container)
