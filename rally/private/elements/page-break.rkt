#lang racket/base
;; A mark in a tree that paginate starts a new page at (layer 4; rally #561).
;;
;;   (column (text "The year") (page-break) (text "The rooms"))
;;
;; It draws a thin rule across its width, so a person printing sees where the page ends. It takes no input.
(require "../base/geom.rkt" "../drawing/gfx.rkt" "../tree/element.rkt" "../paint-kit/base.rkt")
(provide page-break page-break?)

(define-element page-break
  #:properties look-properties
  #:intrinsic (lambda (_el) (size 24 10))
  #:paint (lambda (el g w h)
            (define ink (look-ref (element-look el) 'foreground))
            (when ink (stroke-line! g ink 1 0 (/ h 2) w (/ h 2))))
  #:role 'separator)
