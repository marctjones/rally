#lang racket/base
;; The names an element style may use (layer 0), for style.rkt's element-style to check while it
;; expands. They repeat what the modules that own them define, because an expander cannot read a
;; run-time table; tests/rally-theme-test.rkt fails when the two differ.
(provide style-states style-properties)

;; What an element can be in (private/element.rkt, root.rkt) and what Rally's own types add.
(define style-states '(hover pressed focused focus-visible disabled checked invalid))

(define colours
  '(window surface control control-hover control-pressed control-disabled subtle-hover subtle-pressed
    text text-2 text-disabled stroke stroke-strong divider line-highlight accent accent-hover accent-pressed
    accent-text on-accent focus-outer focus-inner success caution match error smoke selection on-selection shadow))
(define metrics
  '(radius-sm radius-md list-row-pad list-pad list-inset list-indent list-marker mark-size control-height
    motion-fast motion-normal motion-loop))
(define fonts '(bold caption body body-strong subtitle title display))

;; The effects of the default theme (theme/default.rkt): an outline that a border may be, and shadows.
(define lines '(control-line))
(define shadows '(shadow-card shadow-flyout))

;; Each look property (controls/base.rkt), transition, and those of every element that a style is most use for, and the theme names its value may be.
(define style-properties
  (hasheq 'background (append lines colours) 'border (append lines colours) 'foreground colours 'focus colours
          'radius metrics 'border-width metrics 'control-height metrics 'padding-x metrics
          'font fonts 'shadow shadows 'shadow-radius metrics 'opacity '()
          'transition #f))   ; a rule's own: motion.rkt's transitions, which name no colour or metric directly
