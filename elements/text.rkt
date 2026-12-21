#lang racket/base
;; text (layer 4; primitive): measures and draws one run of text. Its name in the API is `label`.
;;
;;   (label "Name" #:style-class 'caption)
;;   (label "OK" #:look-from 'parent)      in a pressable: the pressable's font and colour, by state
;;
;; A primitive because nothing else measures and draws text. The pointer goes through a label to
;; what is under it, unless the label has a tooltip or a context menu of its own.
(require racket/contract/base racket/math "../geom.rkt" "../element.rkt"
         (only-in "../look.rkt" text-size)
         "../controls/base.rkt")
(provide label label-class label? draw-label*)

(define (draw-label* g w h s look) (draw-text-in g s 0 0 w h look))
(define (font-of el) (look-ref (element-look el) 'font))

(define-element label
  #:props (append look-props (props [text "" measure paint a11y #:contract string?]))
  #:content 'text
  #:intrinsic (lambda (el)
                (define-values (w h) (text-size (measure-gfx-for el) (prop-ref el 'text) (font-of el)))
                (size (max 1 (exact-ceiling w)) (+ (exact-ceiling h) 2)))
  #:paint (lambda (el g w h) (draw-label* g w h (prop-ref el 'text) (element-look el)))
  #:hit (lambda (el x y) (and (or (prop-ref el 'context-menu) (prop-ref el 'tooltip)) #t))
  #:role 'label)
