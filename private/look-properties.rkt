#lang racket/base
;; The look properties, which an element style sets and a painter reads (layer 1; docs/DESIGN.md §6), as a list for
;; #:properties, and their names for element-style to check while it expands: both from one definition.
(require (for-syntax racket/base) "element.rkt" "../font.rkt" "../text-style.rkt" racket/contract/base)
(provide look-properties (for-syntax look-property-names))

(define-syntax-rule (define-look-properties id names-id [name . spec] ...)
  (begin
    (define id (properties [name . spec] ...))
    (define-for-syntax names-id '(name ...))))

;; Of a text-style only what makes a font means anything here; the others are refused and not dropped in silence.
(define (font-style? v)
  (and (text-style? v)
       (not (or (text-style-color v) (text-style-background v) (text-style-underline v) (text-style-strike v)))))
(define font-value/c
  (flat-named-contract '(or/c #f symbol? font? text-style?)
                       (lambda (v) (or (not v) (symbol? v) (font? v) (font-style? v)))))

;; background, border: a paint, which is a colour or a gradient (paint.rkt), or the name of a role or an effect of the
;; theme's; foreground: a colour role or a colour; radius: a metric name or a number;
;; font: #f for the theme's, 'bold for its bold font, or a type role ('caption 'body 'body-strong
;; 'subtitle 'title 'display), a font, or a text-style laid over the theme's font, (text-style #:size 1.5) for one
;; half as large again; focus: the focus ring's colour; border-width in pixels;
;; control-height: a box's height (a metric name, so density sets it); padding-x: the inset of a button's content from
;; its box's sides.
(define-look-properties look-properties look-property-names
  [background #f paint] [border #f paint] [foreground 'text paint] [focus 'accent paint]
  [radius 0 paint] [border-width 1 paint] [font #f measure paint #:contract font-value/c]
  [control-height 'control-height measure paint]
  [padding-x 0 measure paint])
