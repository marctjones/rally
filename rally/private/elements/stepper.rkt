#lang racket/base
;; stepper (layer 4; primitive, rally #212): two small buttons, one above the other, that step something up or down: beside a
;; number field (controls/number-field.rkt), or alone. A press steps at once, and again and again while it is held.
;;
;;   (stepper #:on-step (lambda (by) (signal-update! n (lambda (v) (+ v by)))))      ; by is 1 or -1
;;
;; Where half of its height is too low for a finger (the metric 'touch-size), the halves stand side by side: down, then up.
;;
;; It takes no focus and assistive technology is not told of it: what it steps has the keys and the actions for that.
;; #:up? and #:down? say whether there is anywhere to go. The element style 'stepper has the box, and the parts half,
;; over, held and disabled for how a half looks.
(require "../base/contract.rkt" "../base/geom.rkt" "../drawing/gfx.rkt" "../drawing/icon.rkt" (only-in "../drawing/theme.rkt" theme-metric) "../tree/element.rkt" "../mechanisms/input.rkt" "../runtime/behavior.rkt" (only-in "../runtime/element-services.rkt" element-theme)
         "../tree/semantics.rkt" "../paint-kit/base.rkt")
(provide stepper stepper-type stepper-style-names (contract-out [stepper? (-> any/c boolean?)]))

(define mark 10)   ; its padding-x is what is on each side of the chevrons
(define (touch-size el) (theme-metric (element-theme el) 'touch-size))
(define (side-by-side? el) (< (/ (look-ref (element-look el) 'control-height) 2) (touch-size el)))
(define (width el)
  (define w (+ mark (* 2 (look-ref (element-look el) 'padding-x))))
  (if (side-by-side? el) (* 2 (max w (touch-size el))) w))
;; The halves' rectangles in a stepper of w by h: up, down.
(define (halves el w h)
  (cond [(side-by-side? el) (define mid (floor (/ w 2))) (list (rect mid 0 (- w mid) h) (rect 0 0 mid h))]
        [else (define mid (floor (/ h 2))) (list (rect 0 0 w mid) (rect 0 mid w (- h mid)))]))
(define (half-at el x y)
  (define b (element-bounds el))
  (cond [(side-by-side? el) (if (< x (/ (rect-w b) 2)) 'down 'up)]
        [else (if (< y (/ (rect-h b) 2)) 'up 'down)]))
(define (half-enabled? el half) (and (element-enabled? el) (property el (if (eq? half 'up) 'up? 'down?))))

(define (paint el g w h)
  (define look (element-look el))
  (draw-box! g 0 0 w h look)
  (for ([half (in-list '(up down))] [r (in-list (halves el w h))])
    (define on? (half-enabled? el half))
    (define over? (and on? (eq? half (element-datum el 'over #f))))
    (define part (element-look el (cond [(not on?) 'disabled]
                                        [(and over? (has-state? el 'pressed)) 'held]
                                        [over? 'over]
                                        [else 'half])))
    (draw-look! g (+ (rect-x r) 1) (+ (rect-y r) 1) (- (rect-w r) 2) (- (rect-h r) 2) part (fill-ground (- (look-ref look 'radius 0) 1)))
    (draw-icon! g (if (eq? half 'up) 'chevron-up 'chevron-down) (+ (rect-x r) (/ (- (rect-w r) mark) 2)) (+ (rect-y r) (floor (/ (- (rect-h r) mark) 2))) mark
                (look-ref part 'foreground (look-ref look 'foreground)))))

(define (on-event el e)
  (define (over! half)
    (unless (eq? half (element-datum el 'over #f)) (hash-set! (element-data el) 'over half) (invalidate! el '(paint))))
  (case (event-type e)
    [(pointer-down) (over! (half-at el (event-x e) (event-y e)))]
    [(pointer-move) (over! (and (has-state? el 'hover) (half-at el (event-x e) (event-y e))))]   ; a press is followed outside it too
    [(pointer-leave) (over! #f)])
  (hold-behavior el e
    (lambda ()
      (define half (element-datum el 'over #f))
      (when (and half (half-enabled? el half)) (run-callback! el 'on-step (if (eq? half 'up) 1 -1))))))

(define-element stepper
  #:style-names (#:parts (half over held disabled))
  #:properties (append look-properties
                       (properties [padding-x 'stepper-reach measure paint]
                                   [on-step #f #:contract (or/c #f (takes/c (-> (or/c 1 -1) any)))]
                                   [up? #t paint #:contract boolean?] [down? #t paint #:contract boolean?]))
  #:intrinsic (lambda (el) (size (width el) (look-ref (element-look el) 'control-height)))
  #:paint paint
  #:on-event on-event
  #:cursor (lambda (el x y) 'default)
  #:role 'generic-container)
