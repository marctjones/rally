#lang racket/base
;; progress (layer 4; primitive): a bar that shows how far work has come.
;;
;;   (progress #:name "Copying" #:value done)     done: a signal of a number from 0 to 1
;;   (progress #:name "Searching" #:value #f)     work goes on, and how much is left is not known
;;
;; It takes no input. Assistive technology reads its value in percent, or that it is busy. Right to left, it fills from
;; the right. With no value the middle of the bar is filled, which no value shows.
;; Element style 'progress: the part 'track is the whole bar, 'fill the part done.
(require racket/contract/base racket/math "../geom.rkt" "../gfx.rkt" "../private/element.rkt" "../semantics.rkt" (only-in "../words.rkt" word) "../controls/base.rkt")
(provide progress progress-type
         (contract-out
          [progress? (-> any/c boolean?)]
          [draw-progress* (->* (gfx? real? real? (or/c #f (real-in 0 1)) (and/c hash? immutable?) (and/c hash? immutable?)) (#:from-end? any/c) any)]))

(define thickness 6)

(define (draw-progress* g w h v track fill #:from-end? [from-end? #f])
  (define y (floor (/ (- h thickness) 2)))
  (define (bar look x bw)
    (define c (look-ref look 'background))
    (when (and c (> bw 0)) (fill-rounded-rect! g c x y bw thickness (min (/ bw 2) (/ thickness 2)))))
  (draw-box* g 0 y w thickness (hash-set track 'radius (/ thickness 2)))
  (cond [v (define done (round (* v w))) (bar fill (if from-end? (- w done) 0) done)]
        [else (bar fill (round (/ w 3)) (round (/ w 3)))]))

(define-element progress
  #:properties (append look-properties (properties [value 0 paint accessibility #:contract (or/c #f (real-in 0 1))]))
  #:intrinsic (lambda (el) (size 160 (+ thickness 2)))
  #:paint (lambda (el g w h)
            (draw-progress* g w h (property el 'value) (element-look el 'track) (element-look el 'fill)
                            #:from-end? (eq? (property el 'direction) 'rtl)))
  #:hit (lambda (el x y) (and (property el 'tooltip) #t))
  #:role 'progress
  #:semantics (lambda (el)
                (define v (property el 'value))
                (define percent (and v (exact-round (* 100 v))))
                (semantics #:role 'progress #:value percent
                           #:states (if v '(read-only) '(read-only busy))
                           #:extras (if v (list '(min . 0) '(max . 100) (cons 'value-text (word 'percent (number->string percent)))) '()))))
