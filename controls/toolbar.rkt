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
;; An action (action.rkt) among them becomes a button with its title, menu-bar.rkt's menu-separator a
;; divider, and a list of either is taken as its items, so one list of actions makes a toolbar, a menu
;; and a context menu: (toolbar (list save menu-separator close)).
;;
;; It accepts every keyword of a stack. The element style 'toolbar styles its band (part 'band: the
;; background and the line on its edge) and 'toolbar-separator the divider between groups.
(require racket/contract/base racket/list "../geom.rkt" "../gfx.rkt" "../private/element.rkt" "../layout.rkt"
         "../action.rkt" (only-in "../menu-bar.rkt" menu-separator?)
         "../elements/image.rkt" "../elements/button.rkt" "base.rkt")
(provide toolbar
         (contract-out [toolbar? (-> any/c boolean?)]
                       [toolbar-separator (->* () (#:orientation (or/c 'vertical 'horizontal)) element?)]))

;; The band: a toolbar's line is on its bottom edge, a status bar's on its top.
(define (draw-band el g w h)
  (define look (element-look el 'band))
  (define bg (look-ref look 'background #f))
  (when bg (fill-rect! g bg 0 0 w h))
  (define line (look-ref look 'border #f))
  (when line (fill-rect! g line 0 (if (eq? (property el 'style-class) 'status) 0 (- h 1)) w 1)))

(define toolbar
  (control-procedure 'toolbar stack-type '(#:orientation)
    (lambda (opts pass . kids)
      ;; it roves along its own axis, whichever the caller chose
      (define axis (hash-ref opts '#:orientation 'horizontal))
      (apply pass stack #:orientation axis #:roving axis #:gap 2 #:padding 4 #:align 'center
             #:style 'toolbar #:role 'toolbar #:backdrop draw-band
             (for/list ([k (in-list (flatten kids))] #:when k)
               (cond [(action? k) (button #:action k #:style-class 'subtle #:min-width 0)]
                     [(menu-separator? k)
                      (toolbar-separator #:orientation (if (eq? axis 'horizontal) 'vertical 'horizontal))]
                     [else k]))))))
(define (toolbar? v) (and (stack? v) (eq? (property v 'style) 'toolbar)))

;; A thin divider between groups of a toolbar; decorative.
(define (toolbar-separator #:orientation [orientation 'vertical])
  (define v? (eq? orientation 'vertical))
  (canvas (lambda (g w h look)
             (define c (look-ref look 'border #f))
             (when c
               (if v?
                   (fill-rect! g c (floor (/ w 2)) 4 1 (max 0 (- h 8)))
                   (fill-rect! g c 4 (floor (/ h 2)) (max 0 (- w 8)) 1))))
           #:width (if v? 9 16) #:height (if v? 16 9)
           #:style 'toolbar-separator #:role 'separator))
