#lang racket/base
;; progress (layer 4; primitive): a bar that shows how far work has come.
;;
;;   (progress #:name "Copying" #:value done)     done: a signal of a number from 0 to 1
;;   (progress #:name "Searching" #:value #f)     work goes on, and how much is left is not known
;;
;; It takes no input. Assistive technology reads its value in percent, or that it is busy. Right to left, it fills from
;; the right. With no value a third of the bar goes along it again and again, or stands in the middle, which no value
;; shows, when nothing may move.
;; Element style 'progress: the part 'track is the whole bar, 'fill the part done. The fill's 'transition may cover 'value,
;; the way to a new value, and 'busy, one trip along the bar.
(require racket/contract/base racket/math "../geom.rkt" "../gfx.rkt" "../private/element.rkt" "../semantics.rkt" (only-in "../words.rkt" word) "../moving.rkt" "../controls/base.rkt")
(provide progress progress-type progress-style-names
         (contract-out
          [progress? (-> any/c boolean?)]
          [draw-progress! (->* (gfx? real? real? (or/c #f (real-in 0 1)) (and/c hash? immutable?) (and/c hash? immutable?)) (#:from-end? any/c #:phase (or/c #f (real-in 0 1))) any)]))

(define thickness 6)

;; phase: with no value, how far along its trip the moving third is, or #f to stand still.
(define (draw-progress! g w h v track fill #:from-end? [from-end? #f] #:phase [phase #f])
  (define y (floor (/ (- h thickness) 2)))
  (define (bar look x bw)
    (define c (look-ref look 'background))
    (when (and c (> bw 0)) (fill-rounded-rect! g c x y bw thickness (min (/ bw 2) (/ thickness 2)))))
  (draw-box! g 0 y w thickness (hash-set track 'radius (/ thickness 2)))
  (define third (/ w 3))
  (cond [v (define done (round (* v w))) (bar fill (if from-end? (- w done) 0) done)]
        [phase   ; from outside one end to outside the other
         (define from (- (* (if from-end? (- 1 phase) phase) (+ w third)) third))
         (define left (max 0 from))
         (bar fill left (- (min w (+ from third)) left))]
        [else (bar fill (round third) (round third))]))

(define-element progress
  #:style-names (#:parts (track fill))
  #:properties (append look-properties (properties [value 0 paint accessibility #:contract (or/c #f (real-in 0 1))]))
  #:intrinsic (lambda (el) (size 160 (+ thickness 2)))
  #:paint (lambda (el g w h)
            (define (within x) (and x (max 0 (min 1 x))))   ; a transition's curve may go past its end
            (define v (within (motion-value el 'value (property el 'value) #:part 'fill)))
            (draw-progress! g w h v (element-look el 'track) (element-look el 'fill)
                            #:phase (and (not v) (within (motion-phase el 'busy #:part 'fill)))
                            #:from-end? (eq? (property el 'direction) 'rtl)))
  #:hit (lambda (el x y) (and (property el 'tooltip) #t))
  #:role 'progress
  #:semantics (lambda (el)
                (define v (property el 'value))
                (define percent (and v (exact-round (* 100 v))))
                (semantics #:role 'progress #:value percent
                           #:states (if v '(read-only) '(read-only busy))
                           #:extras (if v (list '(min . 0) '(max . 100) (cons 'value-text (word 'percent (number->string percent)))) '()))))
