#lang racket/base
;; image and canvas (layer 4; primitives): pictures. An image shows a Fluent icon by name or a picture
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
;;
;; on-key answers #f for a key it did not use, which then does what it does in the window (rally #379). Tab and
;; Shift-Tab are the canvas's only on #t: most procedures answer whatever their last expression did, and one that never
;; thought of Tab would keep the keyboard in the canvas.
;; on-pointer is given 'context-menu too; the canvas takes that event only when the action answers #t, so a canvas
;; with #:on-pointer still opens a context menu (rally #486).
(require "../base/contract.rkt" racket/math "../base/geom.rkt" "../drawing/gfx.rkt" "../mechanisms/input.rkt"
         "../tree/element.rkt" "../tree/action.rkt" "../drawing/icon.rkt" "../drawing/picture.rkt"
         "../paint-kit/base.rkt" (only-in "../drawing/theme.rkt" theme-metric) (only-in "../runtime/element-services.rkt" element-theme))
(define picture/c (or/c #f icon-name? picture?))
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

;; Without a size it is 16, as is promised (rally #699), and with #f as large as the theme's metric icon-size, which grows with the text.
(define (size-of el) (or (property el 'size) (theme-metric (element-theme el) 'icon-size)))
(define-element image
  #:properties (append look-properties
                  (properties [picture #f paint accessibility #:contract picture/c]
                         [size 16 measure paint #:contract (or/c #f (>/c 0))]))
  #:content 'picture
  #:intrinsic (lambda (el) (size (size-of el) (size-of el)))
  #:paint (lambda (el g w h)
            (draw-picture! g w h (property el 'picture) (size-of el) (element-look el)
                         #:direction (property el 'direction)))
  #:hit (lambda (el x y) (and (property el 'tooltip) #t))
  #:role 'image)

;; An icon is an image of an icon name.
(define icon image)

;; Whether on-key's answer to e says that the key was used
(define (used-key? e answer)
  (define moves-focus? (and (eq? (key-event-key e) 'tab) (null? (remq 'shift (key-event-mods e)))))
  (if moves-focus? (eq? answer #t) (and answer #t)))

(define-element canvas
  #:properties (append look-properties
                  (properties [draw #f paint #:incomparable #:contract (or/c #f (takes/c (-> gfx? real? real? hash? any)))]
                              [on-pointer #f #:contract (or/c #f (takes/c (-> event? any)))]
                              [on-key #f #:contract (or/c #f (takes/c (-> key-event? any/c)))]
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
            (define drawn (if d (perform #:default hook-failed #:element el #:kind 'paint #:name 'draw d g w h (element-look el)) (void)))
            ;; inside the box, over the drawing: a canvas clips nothing for itself and has no margin (#35)
            (when (and (focused? el) (property el 'focus-ring?))
              (define m (ring-reach el))
              (draw-ring! g el m m (max 0 (- w (* 2 m))) (max 0 (- h (* 2 m)))))
            drawn)   ; a drawing that failed leaves the last one
  ;; the action gets the event struct: a pointer-event or wheel-event in the canvas's coordinates. The canvas takes
  ;; every one of those but 'context-menu, which it takes only when the action used it, as a key-event is taken:
  ;; a canvas with #:on-pointer still opens a context menu (rally #486). A key-event is taken when the action used it.
  #:on-event (lambda (el e)
               (cond
                 [(key-event? e) (let ([f (property el 'on-key)]) (and f (used-key? e (perform #:default #f #:element el #:name 'on-key f e))))]
                 [(and (pointer-event? e) (eq? (event-type e) 'context-menu))
                  (let ([f (property el 'on-pointer)])
                    (and f (eq? (perform #:default #f #:element el #:name 'on-pointer f e) #t)))]
                 [else (and (property el 'on-pointer) (not (focus-event? e)) (begin (run-callback! el 'on-pointer e) #t))]))
  #:focusable? (lambda (el) (and (property el 'on-key) #t))
  #:hit (lambda (el x y) (and (or (property el 'tooltip) (property el 'on-pointer)) #t))
  #:role 'canvas)
