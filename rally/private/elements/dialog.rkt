#lang racket/base
;; dialog (layer 4; primitive, rally #215): a box in the middle of the window, over all of it, which is dimmed and takes no
;; press, wheel or key until the dialog closes.
;;
;;   (dialog #:title "New folder" #:open? asking? #:on-dismiss (lambda () (signal-set! asking? #f))
;;           #:default (action 'create "Create" #:enabled? named? #:run create!)
;;           (text-field name))
;;
;; It is a popup of the kind 'modal (popup.rkt, root.rkt), so it stands anywhere in the tree and takes no room there, and
;; open? goes one way as a popup's does. The layer over the window, which dims it and centres the box, is the element type
;; here; the box is a column. Escape and Cancel dismiss it. Return, when nothing in it takes the key, runs #:default. That
;; action does not close the dialog by itself: what was filled in may be refused, so the program sets open? to #f.
(require "../base/contract.rkt" racket/list "../base/geom.rkt" "../drawing/gfx.rkt" "../tree/element.rkt" "../runtime/element-services.rkt" "../mechanisms/layout.rkt" "../mechanisms/input.rkt"
         "../tree/action.rkt" "../tree/signal.rkt" "../drawing/theme.rkt" (only-in "../base/words.rkt" word)
         "../paint-kit/base.rkt" "button.rkt" "popup.rkt" "text.rkt")
(provide dialog dialog-layer-style-names make-dialog-layer
         (contract-out [dialog? (-> any/c boolean?)]
                       [dialog-shown? (-> dialog? boolean?)]))

(define margin 24)         ; what is left of the window around the box, at least
(define box-padding 20)

(define (box-of layer) (car (in-flow-children layer)))

(define (layout-layer layer c)
  (define s (size (constraints-max-w c) (constraints-max-h c)))
  (define box (box-of layer))
  (define room (constraints-deflate (loose (size-w s) (size-h s)) (* 2 margin) (* 2 margin)))
  ;; as wide as its content wants to be, and no wider: a column takes all the width it is offered
  (define b (layout-child! box (constraints-with-max room #:w (min (constraints-max-w room) (size-w (intrinsic-size box))))))
  (place-child! box (floor (/ (- (size-w s) (size-w b)) 2)) (floor (/ (- (size-h s) (size-h b)) 2)))
  s)

(define (layer-key! layer e)
  (and (key-event? e) (eq? (event-type e) 'key-down) (null? (event-mods e))
       (case (key-event-key e)
         ;; a list of suggestions that is open over the dialog closes first (root.rkt)
         [(escape) (and (eq? layer (car (root-overlays (element-root-of layer)))) (begin (run-callback! layer 'on-escape) #t))]
         [(enter)
          (define a (property layer 'on-enter))
          (when a
            (if (action-enabled-now? a)
                (run-callback! layer 'on-enter)
                ;; why it does nothing, at its button
                (let ([b (element-datum layer 'default-button #f)]) (when b (root-explain-element! (element-root-of layer) b)))))
          (and a #t)]
         [else #f])))

(define-element dialog-layer
  #:style-names (#:parts (scrim box))
  #:properties (append look-properties
                       (properties [on-escape #f #:contract (or/c #f (takes/c (-> any)))]
                                   [on-enter #f #:contract (or/c #f action?)]))
  #:layout layout-layer
  ;; its own background is for a material (material.rkt), glass over the window, which the root lays under the scrim
  #:paint (lambda (layer g w h)
            (draw-part! g layer 'scrim 0 0 w h (fill-ground #f)))
  ;; all of the window is the layer's, so nothing behind it is hit
  #:hit (lambda (layer x y) #t)
  #:on-event layer-key!
  #:role 'generic-container)

;; The box's look is the layer's part 'box. The box throws the shadow, by its own style.
(define ((draw-behind layer) box g w h)
  (draw-part! g layer 'box 0 0 w h))

;; The buttons at the end edge, in the order of the theme's axis 'dialog-buttons: the default one last, or first as on
;; Windows, where Cancel is last. others stand at the start edge.
(define (button-row theme default others cancel)
  (define leading (if (eq? (car (theme-axis theme 'dialog-buttons)) 'ok) (list default cancel) (list cancel default)))
  (and (or default cancel (pair? others))
       (row #:gap 8 others (text "" #:grow 1) leading)))

;; The whole of a dialog, to lie over a window: a popup's content, or an overlay that a root opens by itself (controls/ask-record.rkt).
;; What takes the focus first is what its data has as 'first-focus, a thunk.
(define (make-dialog-layer content dismiss! #:title title #:default default #:others [others '()] #:cancel? [cancel? #t]
                           #:width [width #f] #:min-width [min-width 320] #:max-width [max-width 560] #:gap [gap 12])
  (define default-button (and default (button #:action default #:style-class 'accent)))
  (define box
    (column #:style 'dialog #:role 'dialog #:states '(modal) #:padding box-padding #:gap gap #:width width #:min-width min-width #:max-width max-width
            #:name title
            (and title (text title #:font 'subtitle #:wrap? #t))
            content
            (button-row (current-theme) default-button (for/list ([a (in-list others)]) (button #:action a))
                        (and cancel? (button (word 'cancel) #:action dismiss!)))))
  (define layer (dialog-layer #:style 'dialog-layer #:on-escape dismiss! #:on-enter default box))
  (set-property! box 'backdrop (draw-behind layer))
  ;; the focus goes to what is to be filled in, or to the default button when there is nothing
  (define its-buttons (if default-button (list default-button) '()))
  (define (ready? el) (and (element-focusable? el) (element-enabled? el)))      ; one that is off and says why takes the focus too
  (define (first-focus)
    (or (for*/first ([c (in-list (filter element? (flatten content)))] [el (in-list (cons c (element-descendants c)))]
                     #:when (ready? el))
          el)
        (let ([all (append its-buttons (element-descendants box))]) (or (findf ready? all) (findf element-focusable? all)))))
  (hash-set! (element-data layer) 'first-focus first-focus)
  (hash-set! (element-data layer) 'default-button default-button)
  layer)

(define-properties own-properties
  [open? #f measure #:contract boolean?]
  [on-dismiss #f #:contract (or/c #f (takes/c (-> any)))]
  [title #f #:contract (or/c #f string?)]
  [default #f #:contract (or/c #f action?)]
  [others '() #:contract (listof action?)]
  [cancel? #t #:contract boolean?]
  [width #f #:contract (or/c #f (>=/c 0))]
  [min-width 320 #:contract (>=/c 0)]
  [max-width 560 #:contract (>=/c 0)]
  [gap 12 #:contract (>=/c 0)])

(define-control dialog popup-type own-properties #:without '(placement anchor kind match-width?)
  (lambda (opts pass . content)
    (define (opt k) (hash-ref opts k))
    ;; one whose open? is a signal stays until the program sets it
    (define (dismiss!)
      (set-uncontrolled! el 'open? #f)
      (run-callback! el 'on-dismiss))
    (define layer
      (make-dialog-layer content dismiss! #:title (opt '#:title) #:default (opt '#:default) #:others (opt '#:others) #:cancel? (opt '#:cancel?)
                         #:width (opt '#:width) #:min-width (opt '#:min-width) #:max-width (opt '#:max-width) #:gap (opt '#:gap)))
    (define el (pass popup #:kind 'modal #:open? (opt '#:open?) #:on-dismiss (opt '#:on-dismiss) layer))
    (hash-set! (element-data el) 'dialog #t)
    el))
(define (dialog? v) (and (popup? v) (element-datum v 'dialog #f)))
(define (dialog-shown? d) (popup-shown? d))
