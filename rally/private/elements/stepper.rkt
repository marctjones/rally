#lang racket/base
;; stepper (layer 4; primitive, rally #212): two small buttons, one above the other, that step something up or down: beside a
;; number field (controls/number-field.rkt), or alone. A press steps at once, and again and again while it is held.
;;
;;   (stepper #:on-step (lambda (by) (signal-update! n (lambda (v) (+ v by)))))      ; by is 1 or -1
;;
;; It takes no focus and assistive technology is not told of it: what it steps has the keys and the actions for that.
;; #:up? and #:down? say whether there is anywhere to go. The element style 'stepper has the box, and the parts half,
;; over, held and disabled for how a half looks.
(require racket/contract/base "../base/geom.rkt" "../drawing/gfx.rkt" "../drawing/icon.rkt" "../tree/element.rkt" "../mechanisms/input.rkt" "../runtime/behavior.rkt"
         "../tree/semantics.rkt" "../paint-kit/base.rkt")
(provide stepper stepper-type stepper-style-names (contract-out [stepper? (-> any/c boolean?)]))

(define mark 10)   ; its padding-x is what is on each side of the chevrons
(define (width el) (+ mark (* 2 (look-ref (element-look el) 'padding-x))))
(define (half-at el y) (if (< y (/ (rect-h (element-bounds el)) 2)) 'up 'down))
(define (half-enabled? el half) (and (element-enabled? el) (property el (if (eq? half 'up) 'up? 'down?))))

(define (paint el g w h)
  (define look (element-look el))
  (define mid (floor (/ h 2)))
  (draw-box! g 0 0 w h look)
  (for ([half (in-list '(up down))] [y (in-list (list 0 mid))] [half-h (in-list (list mid (- h mid)))])
    (define on? (half-enabled? el half))
    (define over? (and on? (eq? half (element-datum el 'over #f))))
    (define part (element-look el (cond [(not on?) 'disabled]
                                        [(and over? (has-state? el 'pressed)) 'held]
                                        [over? 'over]
                                        [else 'half])))
    (draw-look! g 1 (+ y 1) (- w 2) (- half-h 2) part (fill-ground (- (look-ref look 'radius 0) 1)))
    (draw-icon! g (if (eq? half 'up) 'chevron-up 'chevron-down) (/ (- w mark) 2) (+ y (floor (/ (- half-h mark) 2))) mark
                (look-ref part 'foreground (look-ref look 'foreground)))))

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
  #:style-names (#:parts (half over held disabled))
  #:properties (append look-properties
                       (properties [padding-x 'stepper-reach measure paint]
                                   [on-step #f #:contract (or/c #f (takes/c (-> (or/c 1 -1) any)))]
                                   [up? #t paint #:contract boolean?] [down? #t paint #:contract boolean?]))
  #:intrinsic (lambda (el) (size (width el) (look-ref (element-look el) 'control-height 24)))
  #:paint paint
  #:on-event on-event
  #:cursor (lambda (el x y) 'default)
  #:role 'generic-container)
