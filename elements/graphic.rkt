#lang racket/base
;; graphic (layer 4; primitive): draws a picture in a square of its size: a Fluent icon by name, a
;; bitmap, or a procedure (g w h look) that draws with gfx.rkt in the element's look.
;;
;;   (graphic 'folder #:size 16)                         an icon, in the look's foreground
;;   (graphic (lambda (g w h look) ...) #:size 14 #:look-from 'box)
;;   (icon 'save)                                        the same as (graphic 'save), by its usual name
;;
;; A primitive because it is the one element that draws arbitrary pictures. It is decorative to
;; assistive technology unless it has a name, and takes the pointer only when it has a tooltip.
(require racket/contract/base racket/class racket/draw racket/math "../geom.rkt" "../gfx.rkt"
         "../element.rkt" "../icon.rkt" "../controls/base.rkt")
(provide graphic graphic-class graphic? icon draw-graphic*)

(define picture/c (or/c #f icon-name? (is-a?/c bitmap%) (procedure-arity-includes/c 4)))

(define (draw-graphic* g w h picture s look #:direction [direction 'ltr])
  (define x (floor (/ (- w s) 2))) (define y (floor (/ (- h s) 2)))
  (cond
    [(not picture) (void)]
    [(symbol? picture) (draw-icon! g picture x y s (look-ref look 'foreground) #:direction direction)]
    [(procedure? picture) (call-with-translation g x y (lambda () (picture g s s look)))]
    [else (draw-image! g picture x y)]))

(define-element graphic
  #:props (append look-props
                  (props [picture #f paint a11y #:contract picture/c]
                         [size 16 measure paint #:contract (>/c 0)]))
  #:content 'picture
  #:intrinsic (lambda (el) (size (prop-ref el 'size) (prop-ref el 'size)))
  #:paint (lambda (el g w h)
            (draw-graphic* g w h (prop-ref el 'picture) (prop-ref el 'size) (element-look el)
                           #:direction (prop-ref el 'direction)))
  #:hit (lambda (el x y) (and (prop-ref el 'tooltip) #t))
  #:role 'image)

;; An icon is a graphic of an icon name.
(define icon graphic)
