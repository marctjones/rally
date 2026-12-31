#lang racket/base
;; split (layer 4; primitive): two panes and a divider between them that the pointer drags and the
;; keyboard moves, as Rackmac's side panels need. The first pane has the position's size,
;; the second the rest; right to left, the first pane is on the right.
;;
;;   (split-pane side-panel editor #:position 240 #:min 120 #:max 600 #:on-change (lambda (pos) ...))
;;   (split-pane top bottom #:orientation 'vertical)
;;
;; A first pane that is not visible (#:visible? #f, a signal to show and hide a side panel) takes no
;; room and has no divider: the second pane fills the split, as if the first were not there.
;;
;; The divider is focusable: Left and Right (Up and Down when vertical) move it 10 px, with Shift
;; 1 px; Home and End go to the limits. Its accessibility role is 'splitter with the position as
;; its value and a set-value action. Element style 'split: 'background is the divider's line, the 'hover
;; and 'pressed states darken it, 'focus-visible draws the ring.
(require "../base/contract.rkt" racket/math "../base/geom.rkt" "../drawing/gfx.rkt" "../tree/element.rkt" "../tree/semantics.rkt" "../mechanisms/layout.rkt" "../runtime/element-services.rkt" "../mechanisms/input.rkt"
         "../paint-kit/base.rkt")
(provide split-pane split-pane-type
         (contract-out
          [split-pane? (-> any/c boolean?)]
          [split-pane-position (-> split-pane? real?)]
          [draw-split-pane! (->* (gfx? rect? (and/c hash? immutable?)) (#:focused? any/c #:horizontal? any/c #:ring (and/c hash? immutable?)) any)]))

;; The divider's width, all of it hit: the style's padding-x on each side of the line, 1 px in its middle.
(define (grip el) (add1 (* 2 (look-ref (element-look el) 'padding-x))))     ; the line, and as much on each side

(define (h? el) (eq? (property el 'orientation) 'horizontal))
(define (rtl? el) (and (h? el) (eq? (property el 'direction) 'rtl)))
(define (extent el) (let ([b (element-bounds el)]) (if (h? el) (rect-w b) (rect-h b))))

;; The first pane, when it is shown; a hidden one collapses the split to its second pane.
(define (first-shown? el)
  (define kids (element-children el))
  (and (pair? kids) (element-visible? (car kids))))
(define (grip-of el) (if (first-shown? el) (grip el) 0))

;; The position, clamped to the limits and to the space there is (0 while the first pane is hidden).
(define (clamp el p room)
  (define hi (property el 'max))
  (if (first-shown? el)
      (exact-round (max 0 (min room (max (property el 'min) (if (infinite? hi) p (min hi p))))))
      0))
(define (split-pane-position el) (clamp el (property el 'position) (max 0 (- (extent el) (grip-of el)))))

(define (set-position! el p)
  (define room (max 0 (- (extent el) (grip-of el))))
  (define p* (clamp el p room))
  (unless (= p* (split-pane-position el))
    (set-uncontrolled! el 'position p*)
    (invalidate! el '(measure paint accessibility))
    (run-callback! el 'on-change p*)))

;; The divider's rectangle in the element's coordinates.
(define (divider el)
  (define b (element-bounds el)) (define p (split-pane-position el)) (define gw (grip-of el))
  (cond [(not (h? el)) (rect 0 p (rect-w b) gw)]
        [(rtl? el) (rect (- (rect-w b) p gw) 0 gw (rect-h b))]
        [else (rect p 0 gw (rect-h b))]))

(define (draw-split-pane! g d look #:focused? [focused? #f] #:horizontal? [horizontal? #t] #:ring [ring look])
  (define c (look-ref look 'background))
  (when c
    (if horizontal?
        (fill-rect! g c (+ (rect-x d) (quotient (rect-w d) 2)) (rect-y d) 1 (rect-h d))
        (fill-rect! g c (rect-x d) (+ (rect-y d) (quotient (rect-h d) 2)) (rect-w d) 1)))
  ;; the ring stays in the divider, which is all that is painted again when the focus leaves it
  (when focused?
    (define m (+ (look-ref ring 'focus-width 2) (look-ref ring 'focus-gap 1)))
    (draw-look! g (+ (rect-x d) m) (+ (rect-y d) m) (max 0 (- (rect-w d) (* 2 m))) (max 0 (- (rect-h d) (* 2 m))) ring draw-focus-ring!)))

(define (layout el c)
  (define w (if (infinite? (constraints-max-w c)) 600 (constraints-max-w c)))
  (define h (if (infinite? (constraints-max-h c)) 400 (constraints-max-h c)))
  (define kids (element-children el))
  (define gw (grip-of el))
  (define p (clamp el (property el 'position) (max 0 (- (if (h? el) w h) gw))))
  (define rest (max 0 (- (if (h? el) w h) p gw)))
  (when (pair? kids)
    (define a (car kids))
    (layout-child! a (if (h? el) (tight p h) (tight w p)))
    (cond [(not (h? el)) (place-child! a 0 0)]
          [(rtl? el) (place-child! a (- w p) 0)]
          [else (place-child! a 0 0)]))
  (when (and (pair? kids) (pair? (cdr kids)))
    (define b (cadr kids))
    (layout-child! b (if (h? el) (tight rest h) (tight w rest)))
    (cond [(not (h? el)) (place-child! b 0 (+ p gw))]
          [(rtl? el) (place-child! b 0 0)]
          [else (place-child! b (+ p gw) 0)]))
  (size w h))

(define (on-divider? el x y)
  (define d (divider el))
  (and (first-shown? el)
       (<= (rect-x d) x) (< x (+ (rect-x d) (rect-w d))) (<= (rect-y d) y) (< y (+ (rect-y d) (rect-h d)))))

;; Also hears what the panes leave unused, as every element that holds others does: that is not the divider's, and goes on up (rally #722).
(define (on-event el e)
  (case (event-type e)
    [(pointer-down)
     (and (on-divider? el (event-x e) (event-y e))
          (begin
            (claim-press! el)
            (hash-set! (element-data el) 'drag (cons (if (h? el) (event-x e) (event-y e)) (split-pane-position el)))
            #t))]
    [(pointer-move)
     (define d (hash-ref (element-data el) 'drag #f))
     (when (and d (has-state? el 'pressed))
       (define delta (- (if (h? el) (event-x e) (event-y e)) (car d)))
       (set-position! el (+ (cdr d) (if (rtl? el) (- delta) delta))))
     (and d #t)]
    [(pointer-up) (and (hash-ref (element-data el) 'drag #f) (begin (hash-remove! (element-data el) 'drag) #t))]
    [(key-down)
     (define step (if (mod? e 'shift) 1 10))
     (define k (let ([k (key-event-key e)]) (if (rtl? el) (case k [(left) 'right] [(right) 'left] [else k]) k)))
     (define-values (less more) (if (h? el) (values 'left 'right) (values 'up 'down)))
     (cond [(not (focused? el)) #f]
           [(eq? k less) (set-position! el (- (split-pane-position el) step)) #t]
           [(eq? k more) (set-position! el (+ (split-pane-position el) step)) #t]
           [(eq? k 'home) (set-position! el (property el 'min)) #t]
           [(eq? k 'end) (set-position! el (property el 'max)) #t]
           [else #f])]
    [else #f]))

(define-element split-pane
  ;; each pane is cut to its own bounds: a repaint boundary (design §6), as it is a relayout
  ;; boundary by being laid out tight
  #:child-boundaries? #t
  #:properties (append look-properties
                  (properties [padding-x 'divider-reach measure paint]
                         [orientation 'horizontal measure #:contract (or/c 'horizontal 'vertical)] [position 240 measure paint accessibility #:contract (>=/c 0)]
                         [min 0 measure #:contract (>=/c 0)] [max +inf.0 measure #:contract (>=/c 0)] 
                         [on-change #f #:contract (or/c #f (takes/c (-> real? any)))]))
  #:min-content (lambda (_) 0)          ; its panes are cut, and the person moves the line between them
  #:intrinsic (lambda (el)
                (define kids (element-children el))
                (define ss (map intrinsic-size kids))
                (if (h? el)
                    (size (+ (if (first-shown? el) (+ (property el 'position) (grip el)) 0) (if (> (length ss) 1) (size-w (cadr ss)) 0))
                          (for/fold ([m 0]) ([s (in-list ss)]) (max m (size-h s))))
                    (size (for/fold ([m 0]) ([s (in-list ss)]) (max m (size-w s)))
                          (+ (if (first-shown? el) (+ (property el 'position) (grip el)) 0) (if (> (length ss) 1) (size-h (cadr ss)) 0)))))
  #:layout layout
  #:paint (lambda (el g w h)
            (when (first-shown? el)
              (draw-split-pane! g (divider el) (element-look el) #:ring (ring-look el (element-look el))
                            #:focused? (focused? el)
                            #:horizontal? (h? el))))
  ;; only the divider is the split's own; the panes take the pointer elsewhere
  #:hit on-divider?
  #:on-event on-event
  #:cursor (lambda (el x y)
             (and (or (has-state? el 'pressed) (on-divider? el x y)) (if (h? el) 'col-resize 'row-resize)))
  #:focusable? first-shown?
  #:role 'splitter
  #:semantics (lambda (el)
                (semantics #:role 'splitter
                           #:value (split-pane-position el)
                           #:states (if (h? el) '(horizontal) '(vertical))
                           #:actions (hasheq 'set-value (lambda (v) (when (real? v) (set-position! el v)))))))
