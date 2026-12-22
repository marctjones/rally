#lang racket/base
;; text (layer 4; primitive): measures and draws one run of text. Its name in the API is `label`.
;;
;;   (text "Name" #:style-class 'caption)
;;   (text "OK" #:look-from 'parent)      in a button: the button's font and colour, by state
;;
;; A primitive because nothing else measures and draws text. The pointer goes through a label to
;; what is under it, unless the label has a tooltip or a context menu of its own.
(require racket/contract/base racket/math "../geom.rkt" (only-in "../gfx.rkt" gfx?) "../private/element.rkt" "../semantics.rkt"
         (only-in "../look.rkt" text-size)
         "../controls/base.rkt")
(provide text text-type
         (contract-out [text? (-> any/c boolean?)]
                       [draw-text* (->* (gfx? real? real? string? (and/c hash? immutable?)) (#:direction (or/c 'ltr 'rtl)) any)]))

;; At the start edge: the left, or the right where the direction is right to left (#200).
(define (draw-text* g w h s look #:direction [direction 'ltr])
  (draw-text-in g s 0 0 w h look #:end? (eq? direction 'rtl)))
(define (font-of el) (look-ref (element-look el) 'font))

(define-element text
  #:properties (append look-properties (properties [text "" measure paint accessibility #:contract string?]))
  #:content 'text
  #:intrinsic (lambda (el)
                (define-values (w h) (text-size (property el 'text) (font-of el)))
                (size (max 1 (exact-ceiling w)) (+ (exact-ceiling h) 2)))
  #:paint (lambda (el g w h) (draw-text* g w h (property el 'text) (element-look el) #:direction (property el 'direction)))
  #:hit (lambda (el x y) (and (or (property el 'context-menu) (property el 'tooltip)) #t))
  #:role 'label
  #:semantics (lambda (el)
                (define s (property el 'text))
                (semantics #:role 'label #:name (and (not (string=? s "")) s) #:text s)))
