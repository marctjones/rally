#lang racket/base
;; The toolbar (layer 4; design §11): a function over stack. A row of controls, usually icon buttons,
;; that is one stop in the Tab order: a roving group (root.rkt). Tab enters it at the control last
;; used (the first at the start) and leaves it; Left and Right (Up and Down when it is vertical) move
;; between its controls, wrapping, and Home and End go to the ends: the WAI-ARIA toolbar pattern. A
;; status bar is a toolbar with the 'status style class.
;;
;;   (toolbar (icon-button 'save #:name "Save") (toolbar-separator) (icon-button 'search #:name "Find")
;;            #:name "Main")
;;
;; It accepts every keyword of a stack. The control theme 'toolbar styles its band (part 'band: the
;; background and the line on its edge) and 'toolbar-separator the divider between groups.
(require racket/contract/base "../geom.rkt" "../gfx.rkt" "../element.rkt" "../layout.rkt"
         "../elements/graphic.rkt" "base.rkt")
(provide toolbar toolbar? toolbar-separator)

;; The band: a toolbar's line is on its bottom edge, a status bar's on its top.
(define (draw-band el g w h)
  (define look (element-look el 'band))
  (define bg (look-ref look 'background #f))
  (when bg (fill-rect! g bg 0 0 w h))
  (define line (look-ref look 'border #f))
  (when line (fill-rect! g line 0 (if (eq? (prop-ref el 'style-class) 'status) 0 (- h 1)) w 1)))

(define toolbar
  (control-procedure 'toolbar stack-class '()
    (lambda (opts pass . kids)
      (define el (apply pass stack #:orientation 'horizontal #:gap 2 #:padding 4 #:align 'center
                        #:control 'toolbar #:role 'toolbar #:backdrop draw-band
                        (filter values kids)))
      ;; it roves along its own axis, whichever the caller chose
      (set-prop! el 'roving (prop-ref el 'orientation))
      el)))
(define (toolbar? v) (and (stack? v) (eq? (prop-ref v 'control) 'toolbar)))

;; A thin divider between groups of a toolbar; decorative.
(define (toolbar-separator #:orientation [orientation 'vertical])
  (define v? (eq? orientation 'vertical))
  (graphic (lambda (g w h look)
             (define c (look-ref look 'border #f))
             (when c
               (if v?
                   (fill-rect! g c (floor (/ w 2)) 4 1 (max 0 (- h 8)))
                   (fill-rect! g c 4 (floor (/ h 2)) (max 0 (- w 8)) 1))))
           #:size 16 #:width (if v? 9 16) #:height (if v? 16 9)
           #:control 'toolbar-separator #:role 'separator))
