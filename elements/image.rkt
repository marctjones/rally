#lang racket/base
;; image and canvas (layer 4; primitives): pictures. An image shows a Fluent icon by name or a bitmap
;; in a square of its size; a canvas runs a procedure (g w h look) that draws with gfx.rkt in the
;; element's look, over its whole box.
;;
;;   (image 'folder #:size 16)                            an icon, in the look's foreground
;;   (icon 'save)                                         the same as (image 'save), by its usual name
;;   (canvas (lambda (g w h look) ...) #:width 14 #:height 14 #:look-from 'box)
;;   (canvas draw #:on-pointer (lambda (e) ...) #:on-key (lambda (e) ...))   a custom element without
;;                                                                           defining a type
;;
;; Both are decorative to assistive technology unless named, and take the pointer only when they
;; have a tooltip (or, a canvas, an on-pointer action).
(require racket/contract/base racket/class racket/draw racket/math "../geom.rkt" "../gfx.rkt" "../input.rkt"
         "../private/element.rkt" "../action.rkt" "../icon.rkt"
         (only-in "../look.rkt" focus-margin) "../controls/base.rkt")
(define picture/c (or/c #f icon-name? (is-a?/c bitmap%)))
(provide image image-type icon canvas canvas-type
         (contract-out
          [image? (-> any/c boolean?)]
          [canvas? (-> any/c boolean?)]
          [draw-picture! (->* (gfx? real? real? picture/c real? (and/c hash? immutable?)) (#:direction (or/c 'ltr 'rtl)) any)]))

(define (draw-picture! g w h picture s look #:direction [direction 'ltr])
  (define x (floor (/ (- w s) 2))) (define y (floor (/ (- h s) 2)))
  (cond
    [(not picture) (void)]
    [(symbol? picture) (draw-icon! g picture x y s (look-ref look 'foreground) #:direction direction)]
    [else (draw-image! g picture x y)]))

(define-element image
  #:properties (append look-properties
                  (properties [picture #f paint accessibility #:contract picture/c]
                         [size 16 measure paint #:contract (>/c 0)]))
  #:content 'picture
  #:intrinsic (lambda (el) (size (property el 'size) (property el 'size)))
  #:paint (lambda (el g w h)
            (draw-picture! g w h (property el 'picture) (property el 'size) (element-look el)
                         #:direction (property el 'direction)))
  #:hit (lambda (el x y) (and (property el 'tooltip) #t))
  #:role 'image)

;; An icon is an image of an icon name.
(define icon image)

(define-element canvas
  #:properties (append look-properties
                  (properties [draw #f paint #:incomparable #:contract (or/c #f (takes/c (-> gfx? real? real? hash? any)))]
                              [on-pointer #f #:contract (or/c #f (takes/c (-> event? any)))]
                              [on-key #f #:contract (or/c #f (takes/c (-> key-event? any)))]
                              [focus-ring? #t paint #:contract boolean?]
                              [aspect #f measure #:contract (or/c #f (>/c 0))]))
  #:content 'draw
  ;; with an aspect, as high as its style's control-height, so that a theme sizes it, and that many times as wide
  #:intrinsic (lambda (el)
                (define aspect (property el 'aspect))
                (define h (if aspect (look-ref (element-look el) 'control-height) 16))
                (size (* (or aspect 1) h) h))
  #:paint (lambda (el g w h)
            (define d (property el 'draw))
            (when d (perform d g w h (element-look el)))
            ;; inside the box, over the drawing: a canvas clips nothing for itself and has no margin (#35)
            (when (and (focused? el) (property el 'focus-ring?))
              (draw-focus-ring! g focus-margin focus-margin (max 0 (- w (* 2 focus-margin))) (max 0 (- h (* 2 focus-margin)))
                                (element-look el))))
  ;; a canvas that handles input takes every event of its kind: the action gets the event struct
  ;; (pointer-event or wheel-event in the canvas's coordinates, or key-event)
  #:on-event (lambda (el e)
               (define kind (if (key-event? e) 'on-key 'on-pointer))
               (and (property el kind) (not (focus-event? e)) (begin (run-callback! el kind e) #t)))
  #:focusable? (lambda (el) (and (property el 'on-key) #t))
  #:hit (lambda (el x y) (and (or (property el 'tooltip) (property el 'on-pointer)) #t))
  #:role 'image)
