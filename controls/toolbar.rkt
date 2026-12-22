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
;; An action (action.rkt) among them becomes a button, menu-bar.rkt's menu-separator a divider, and a list
;; of either is taken as its items, so one list of actions makes a toolbar, a menu and a context menu:
;; (toolbar (list save menu-separator close)). The button shows the action's icon, with its title as the
;; name and tooltip, or the title when it has no icon; an action that is on or off (#:checked?) is a toggle
;; that shows its state, and pressing it runs the action, which is what changes the state. A press leaves the focus
;; where it is, so a toolbar's Copy copies from the text field the person is in. A submenu (bar-submenu,
;; menu-submenu) in the list is a button with its title that opens its menu below it.
;;
;; It accepts every keyword of a stack. The element style 'toolbar styles its band (part 'band: the
;; background and the line on its edge) and 'toolbar-separator the divider between groups.
(require racket/contract/base racket/list "../geom.rkt" "../gfx.rkt" "../private/element.rkt" "../layout.rkt"
         "../action.rkt" (only-in "../menu-bar.rkt" menu-separator? menu-label-text bar-submenu*? bar-submenu*-label bar-submenu*-items
                                   bar-submenu*-enabled?)
         (only-in "../root.rkt" root-open-overlay!) (only-in "menu.rkt" menu)
         "../signal.rkt" "../elements/image.rkt" "../elements/button.rkt" "icon-button.rkt" "base.rkt")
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
  (control-procedure 'toolbar stack-type
    (properties [orientation 'horizontal #:contract (or/c 'horizontal 'vertical)])
    (lambda (opts pass . kids)
      ;; it roves along its own axis, whichever the caller chose
      (define axis (hash-ref opts '#:orientation 'horizontal))
      (apply pass stack #:orientation axis #:roving axis #:gap 2 #:padding 4 #:align 'center
             #:style 'toolbar #:role 'toolbar #:backdrop draw-band
             (for/list ([k (in-list (flatten kids))] #:when k)
               (cond [(action? k) (action-button k)]
                     [(bar-submenu*? k) (submenu-button k)]
                     [(menu-separator? k)
                      (toolbar-separator #:orientation (if (eq? axis 'horizontal) 'vertical 'horizontal))]
                     [else k]))))))
;; A submenu's button: its title, and a press opens its menu below it.
(define (submenu-button s)
  (define (open!)
    (define o (element-owner (element-root b)))
    (define r (and o (o 'root)))
    (when r
      (define m (menu (bar-submenu*-items s) #:on-close (lambda () (signal-set! open? #f))))
      (signal-set! open? #t)
      (root-open-overlay! r m #f #f #:anchor (element-absolute-bounds b) #:placement 'below #:focus m #:from b
                          #:on-dismiss (lambda () (signal-set! open? #f)))))
  (define open? (signal #f))   ; for assistive technology: whether its menu is open
  (define b (button (menu-label-text (bar-submenu*-label s)) #:action open! #:style-class 'subtle #:min-width 0
                    #:enabled? (bar-submenu*-enabled? s) #:has-popup? #t #:expanded? open?))
  b)
;; An action's button. A check item's state is the action's alone: given as a signal, so that a press never
;; turns the button on by itself, only the action's own change does.
(define (action-button a)
  (define check (action-checked? a))
  (define on (cond [(eq? check 'none) #f] [(signal? check) check] [else (signal check)]))
  (define icon (action-icon a))
  (cond [(and icon on) (icon-button icon #:action a #:focus-on-press? #f #:toggle? #t #:checked? on)]
        [icon (icon-button icon #:action a #:focus-on-press? #f)]
        [on (button #:action a #:focus-on-press? #f #:style-class 'subtle #:min-width 0 #:toggle? #t #:checked? on #:role 'toggle-button)]
        [else (button #:action a #:focus-on-press? #f #:style-class 'subtle #:min-width 0)]))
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
