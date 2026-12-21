#lang racket/base
;; image and canvas (layer 4; primitives): pictures. An image shows a Fluent icon by name or a bitmap
;; in a square of its size; a canvas runs a procedure (g w h look) that draws with gfx.rkt in the
;; element's look, over its whole box.
;;
;;   (image 'folder #:size 16)                            an icon, in the look's foreground
;;   (icon 'save)                                         the same as (image 'save), by its usual name
;;   (canvas (lambda (g w h look) ...) #:width 14 #:height 14 #:look-from 'box)
;;
;; Both are decorative to assistive technology unless named, and take the pointer only when they
;; have a tooltip.
(require racket/contract/base racket/class racket/draw racket/math "../geom.rkt" "../gfx.rkt"
         "../element.rkt" "../icon.rkt" "../controls/base.rkt")
(provide image image-type image? icon draw-image*
         canvas canvas-type canvas?)

(define picture/c (or/c #f icon-name? (is-a?/c bitmap%)))

(define (draw-image* g w h picture s look #:direction [direction 'ltr])
  (define x (floor (/ (- w s) 2))) (define y (floor (/ (- h s) 2)))
  (cond
    [(not picture) (void)]
    [(symbol? picture) (draw-icon! g picture x y s (look-ref look 'foreground) #:direction direction)]
    [else (draw-image! g picture x y)]))

(define-element image
  #:props (append look-props
                  (props [picture #f paint accessibility #:contract picture/c]
                         [size 16 measure paint #:contract (>/c 0)]))
  #:content 'picture
  #:intrinsic (lambda (el) (size (prop-ref el 'size) (prop-ref el 'size)))
  #:paint (lambda (el g w h)
            (draw-image* g w h (prop-ref el 'picture) (prop-ref el 'size) (element-look el)
                         #:direction (prop-ref el 'direction)))
  #:hit (lambda (el x y) (and (prop-ref el 'tooltip) #t))
  #:role 'image)

;; An icon is an image of an icon name.
(define icon image)

(define-element canvas
  #:props (append look-props
                  (props [draw #f paint #:contract (or/c #f (procedure-arity-includes/c 4))]))
  #:content 'draw
  #:intrinsic (lambda (el) (size 16 16))
  #:paint (lambda (el g w h)
            (define d (prop-ref el 'draw))
            (when d (d g w h (element-look el))))
  #:hit (lambda (el x y) (and (prop-ref el 'tooltip) #t))
  #:role 'image)
