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
;; where it is, so a toolbar's Copy copies from the text field the person is in, and it is dimmed while that
;; field has nothing to copy, as a menu's is. A submenu (submenu)
;; in the list is a button with its title that opens its menu below it.
;;
;; What a bar has no room for goes in a menu behind a button at its end (elements/toolbar-panel.rkt).
;;
;; It accepts every keyword of a stack. Its controls are 4 apart, a status bar's 12, since texts have no
;; padding of their own. The element style 'toolbar styles its band (part 'band: the
;; background and the line on its edge) and 'toolbar-separator the divider between groups.
(require racket/contract/base racket/list "../gfx.rkt" "../private/element.rkt"
         "../action.rkt" (only-in "../menu-bar.rkt" menu-separator? menu-label-text submenu*? submenu*-label submenu*-items
                                   submenu*-enabled?)
         (only-in "../root.rkt" element-root-of element-shown-bounds root-add-frame-hook! root-edits root-focused root-open-overlay!
                                root-remove-frame-hook!) (only-in "menu.rkt" menu)
         "../signal.rkt" "../words.rkt" "../elements/image.rkt" "../elements/button.rkt" "../elements/toolbar-panel.rkt" "icon-button.rkt" "../style.rkt" "base.rkt")
(provide toolbar toolbar-style-names
         (contract-out [toolbar? (-> any/c boolean?)]
                       [toolbar-separator (->* () (#:orientation (or/c 'vertical 'horizontal)) element?)]))

(define-style-names toolbar #:parts (band))

;; The band: a toolbar's line is on its bottom edge, a status bar's on its top.
(define (draw-band el g w h)
  (draw-part! g el 'band 0 0 w h
    (lambda (g x y w h look)
      ((fill-ground #f) g x y w h look)
      (define line (look-ref look 'border))
      (when line (fill-rect! g line x (if (eq? (property el 'style-class) 'status) y (+ y h -1)) w 1)))))

(define-control toolbar toolbar-panel-type
  (properties [orientation 'horizontal #:contract (or/c 'horizontal 'vertical)])
  (lambda (opts pass . kids)
    ;; it roves along its own axis, whichever the caller chose
    (define axis (hash-ref opts '#:orientation 'horizontal))
    (define edits (signal (hasheq)))
    (define made
      (for/list ([k (in-list (flatten kids))] #:when k)
        (cond [(action? k) (cons (action-button k edits) k)]
              [(submenu*? k) (cons (submenu-button k) k)]
              [(menu-separator? k)
               (cons (toolbar-separator #:orientation (if (eq? axis 'horizontal) 'vertical 'horizontal)) 'separator)]
              [else (cons k #f)])))
    (define el
      (apply pass toolbar-panel #:orientation axis #:roving axis #:gap (if (eq? (hash-ref opts '#:style-class #f) 'status) 12 4) #:padding 4 #:align 'center
             #:style 'toolbar #:role 'toolbar #:backdrop draw-band (map car made)))
    (define leaving (for/hasheq ([p (in-list made)] #:when (cdr p)) (values (car p) (cdr p))))
    (when (for/or ([item (in-hash-values leaving)]) (not (eq? item 'separator)))
      (toolbar-panel-may-leave! el leaving
        (menu-button (lambda () (toolbar-panel-left el))
                     (lambda (open! open?)
                       (icon-button 'more-horizontal #:name (word 'more) #:action open! #:has-popup? #t #:expanded? open?)))))
    (when (for/or ([item (in-hash-values leaving)]) (and (action? item) (action-edit item)))
      (follow-edits! el edits))
    el))
;; Keeps edits as what the element with the focus takes, looked at after each frame, which every change of focus or
;; selection asks for. While the focus is in the bar itself it stays as it was.
(define (follow-edits! bar edits)
  (define (look! r)
    (define focused (root-focused r))
    (unless (and focused (memq bar (element-ancestors focused))) (signal-set! edits (root-edits r))))
  (while-attached! bar
    (lambda ()
      (define r (element-root-of bar))
      (root-add-frame-hook! r look!)
      (lambda () (root-remove-frame-hook! r look!)))))
;; A button whose press opens a menu of (items) below it. make: (open! open? -> button), open? a signal, for assistive
;; technology: whether the menu is open.
(define (menu-button items make)
  (define (open!)
    (define r (element-root-of b))
    (when r
      (define m (menu (items) #:on-close (lambda () (signal-set! open? #f))))
      (signal-set! open? #t)
      (root-open-overlay! r m #:anchor (element-shown-bounds b) #:placement 'below #:focus m #:from b
                          #:on-dismiss (lambda () (signal-set! open? #f)))))
  (define open? (signal #f))
  (define b (make open! open?))
  b)
;; A submenu's button: its title.
(define (submenu-button s)
  (menu-button (lambda () (submenu*-items s))
               (lambda (open! open?)
                 (button (menu-label-text (submenu*-label s)) #:action open! #:style-class 'subtle #:min-width 0
                         #:enabled? (submenu*-enabled? s) #:has-popup? #t #:expanded? open?))))
;; An action's button. A check item's state is the action's alone: given as a signal, so that a press never
;; turns the button on by itself, only the action's own change does.
(define (action-button a edits)
  (define check (action-checked? a))
  (define on (cond [(eq? check 'none) #f] [(signal? check) check] [else (signal check)]))
  (define icon (action-icon a))
  (define ready? (if (action-edit a) (signal-map (lambda (now) (action-ready? a now)) edits) (action-enabled? a)))
  (cond [(and icon on) (icon-button icon #:action a #:enabled? ready? #:focus-on-press? #f #:toggle? #t #:checked? on)]
        [icon (icon-button icon #:action a #:enabled? ready? #:focus-on-press? #f)]
        [on (button #:action a #:enabled? ready? #:focus-on-press? #f #:style-class 'subtle #:min-width 0 #:toggle? #t #:checked? on
                    #:role 'toggle-button)]
        [else (button #:action a #:enabled? ready? #:focus-on-press? #f #:style-class 'subtle #:min-width 0)]))
(define (toolbar? v) (toolbar-panel? v))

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
