#lang racket/base
;; The pop-up chooser as a Rally element (layer 4): a box showing the chosen item and a chevron;
;; a click, Space or Enter opens its menu in an overlay (root.rkt) below it. In the menu, Up and
;; Down move the highlight, Enter or Space or a click chooses, Escape or a click outside closes it
;; unchanged. Up and Down on the closed chooser step through the items, as macOS's pop-up does.
;;
;;   (chooser #:choices '("System" "Light" "Dark") #:selection 0 #:on-change (lambda (el i) ...))
(require racket/contract/base racket/math racket/list "../geom.rkt" "../gfx.rkt" "../element.rkt" "../root.rkt" "../input.rkt"
         (only-in "../look.rkt" text-size fit-text focus-margin box-pad-x)
         "base.rkt" (only-in "simple.rkt" draw-focus-ring*) (only-in "../a11y.rkt" vnode))
(provide chooser chooser-class chooser? choice-menu choice-menu-class choice-menu?
         draw-chooser* draw-choice-menu* chooser-open?)

(define chevron-w 16)
(define row-h 24)

;; ---- painters -------------------------------------------------------------------------------------

(define (draw-box g x y w h look)
  (define r (look-ref look 'radius 0))
  (fill-rounded-rect! g (look-ref look 'background) x y w h r)
  (stroke-rounded-rect! g (look-ref look 'border) 1 (+ x 0.5) (+ y 0.5) (- w 1) (- h 1) r))

(define (draw-chooser* g w h s look #:focused? [focused? #f])
  (define box-height (look-ref look 'control-height 22))
  (define font (look-ref look 'font))
  (define bx focus-margin) (define bw (- w (* 2 focus-margin)))
  (define by (floor (/ (- h box-height) 2)))
  (draw-box g bx by bw box-height look)
  (define tx (+ bx box-pad-x))
  (define shown (fit-text g s (- bw (* 2 box-pad-x) chevron-w) font))
  (define-values (tw th) (text-size g shown font))
  (draw-text! g shown tx (floor (+ by (/ (- box-height th) 2))) font (look-ref look 'foreground))
  ;; the chevron: a small V in the text colour
  (define cx (- (+ bx bw) box-pad-x 5)) (define cy (+ by (/ box-height 2)))
  (gfx-set-smoothing! g 'smoothed)
  (stroke-line! g (look-ref look 'foreground) 1.5 (- cx 4) (- cy 2) cx (+ cy 2))
  (stroke-line! g (look-ref look 'foreground) 1.5 cx (+ cy 2) (+ cx 4) (- cy 2))
  (gfx-set-smoothing! g 'aligned)
  (when focused? (draw-focus-ring* g bx by bw box-height look)))

(define (draw-choice-menu* g w h items highlight chosen look hl-look)
  (define font (look-ref look 'font))
  (draw-box g 0 0 w h look)
  (for ([s (in-list items)] [i (in-naturals)])
    (define y (+ 4 (* i row-h)))
    (define hl? (eqv? i highlight))
    (when hl? (fill-rounded-rect! g (look-ref hl-look 'background) 4 y (- w 8) row-h 4))
    (define ink (look-ref (if hl? hl-look look) 'foreground))
    (when (eqv? i chosen)                          ; a check mark beside the chosen item
      (gfx-set-smoothing! g 'smoothed)
      (stroke-line! g ink 1.5 10 (+ y 12) 13 (+ y 15))
      (stroke-line! g ink 1.5 13 (+ y 15) 18 (+ y 9))
      (gfx-set-smoothing! g 'aligned))
    (define shown (fit-text g s (- w 32) font))
    (define-values (tw th) (text-size g shown font))
    (draw-text! g shown 24 (floor (+ y (/ (- row-h th) 2))) font ink)))

;; ---- the menu -------------------------------------------------------------------------------------

(define (highlight el) (hash-ref (element-data el) 'highlight (prop-ref el 'chosen)))
(define (set-highlight! el i)
  (define n (length (prop-ref el 'items)))
  (when (positive? n)
    (hash-set! (element-data el) 'highlight (max 0 (min (sub1 n) i)))
    (invalidate! el '(paint a11y))))
(define (choose! el i) (define f (prop-ref el 'on-choose)) (when f (f i)))

(define-element choice-menu
  #:props (append look-props (props [items '() measure paint a11y] [chosen 0 paint a11y] [on-choose #f #:contract (callback/c 1)]))
  #:intrinsic (lambda (el)
                (define font (hash-ref (element-look el) 'font))
                (define widest (for/fold ([m 0]) ([s (in-list (prop-ref el 'items))])
                                 (max m (let-values ([(w h) (text-size (measure-gfx-for el) s font)]) w))))
                (size (exact-ceiling (+ widest 40)) (+ 8 (* row-h (length (prop-ref el 'items))))))
  #:paint (lambda (el g w h)
            (draw-choice-menu* g w h (prop-ref el 'items) (highlight el) (prop-ref el 'chosen)
                               (element-look el) (element-look el 'highlight)))
  #:on-event (lambda (el e)
               (define (row-at y) (quotient (exact-floor (max 0 (- y 4))) row-h))
               (case (ev-type e)
                 [(pointer-move) (set-highlight! el (row-at (ev-y e))) #t]
                 [(click) (choose! el (row-at (ev-y e))) #t]
                 [(key-down)
                  (case (ev-key e)
                    [(down) (set-highlight! el (add1 (highlight el))) #t]
                    [(up) (set-highlight! el (sub1 (highlight el))) #t]
                    [(enter #\space) (choose! el (highlight el)) #t]
                    [else #f])]
                 [else #f]))
  #:focusable? #t
  #:role 'menu
  ;; each choice is a menu item, for the assistive technology to read and press
  #:a11y (hasheq
          'children (lambda (el)
                      (define items (prop-ref el 'items)) (define n (length items))
                      (define w (rect-w (element-bounds el)))
                      (for/list ([s (in-list items)] [i (in-naturals)])
                        (vnode i 'menu-item-radio s #:bounds (rect 0 (+ 4 (* i row-h)) w row-h)
                               #:states (append (if (eqv? i (prop-ref el 'chosen)) '(checked) '())
                                                (if (eqv? i (highlight el)) '(selected) '()))
                               #:actions (hasheq 'press (lambda (arg) (choose! el i)))
                               #:position (add1 i) #:set-size n)))
          'active (lambda (el) (highlight el))))

;; ---- the chooser ----------------------------------------------------------------------------------

(define (menu-of el) (hash-ref (element-data el) 'menu #f))
(define (chooser-open? el) (and (menu-of el) #t))

(define (owner-call el . args) (apply (element-owner (element-root el)) args))

(define (set-selection! el i)
  (unless (eqv? i (prop-ref el 'selection))
    (set-uncontrolled! el 'selection i)
    (define f (prop-ref el 'on-change))
    (when f (f i))))

(define (close-menu! el r)
  (define m (menu-of el))
  (when m
    (hash-remove! (element-data el) 'menu)
    (root-close-overlay! r m)))

(define (open-menu! el r)
  (define b (element-absolute-bounds el))
  (define m (choice-menu #:items (prop-ref el 'choices) #:chosen (prop-ref el 'selection)
                         #:min-width (- (rect-w b) (* 2 focus-margin))
                         #:theme (element-theme el)))
  (set-prop! m 'on-choose (lambda (i) (close-menu! el r) (set-selection! el i)))
  (hash-set! (element-data el) 'menu m)
  (root-open-overlay! r m (+ (rect-x b) focus-margin) (- (+ (rect-y b) (rect-h b)) focus-margin)
                      #:focus m #:on-dismiss (lambda () (hash-remove! (element-data el) 'menu))))

;; The chooser opens its menu through the root it is in, which it reaches with a 'root message.
(define (step! el d)
  (define n (length (prop-ref el 'choices)))
  (when (positive? n) (set-selection! el (max 0 (min (sub1 n) (+ (or (prop-ref el 'selection) 0) d))))))

(define-element chooser
  #:props (append look-props (props [choices '() measure paint a11y #:contract (listof string?)] [selection 0 paint a11y #:contract (or/c #f exact-nonnegative-integer?)] [on-change #f #:contract (callback/c 1)]))
  #:content 'choices
  #:intrinsic (lambda (el)
                (define font (hash-ref (element-look el) 'font))
                (define widest (for/fold ([m 0]) ([s (in-list (prop-ref el 'choices))])
                                 (max m (let-values ([(w h) (text-size (measure-gfx-for el) s font)]) w))))
                (size (exact-ceiling (+ widest (* 2 box-pad-x) chevron-w (* 2 focus-margin) 4))
                      (+ (hash-ref (element-look el) 'control-height) (* 2 focus-margin))))
  #:paint (lambda (el g w h)
            (define cs (prop-ref el 'choices)) (define i (prop-ref el 'selection))
            (draw-chooser* g w h (if (and i (< -1 i (length cs))) (list-ref cs i) "")
                           (element-look el) #:focused? (and (has-state? el 'focused) (element-enabled? el))))
  #:on-event (lambda (el e)
               (case (ev-type e)
                 [(click) (open-menu! el (owner-call el 'root)) #t]
                 [(key-down)
                  (case (ev-key e)
                    [(enter #\space) (open-menu! el (owner-call el 'root)) #t]
                    [(down) (step! el 1) #t]
                    [(up) (step! el -1) #t]
                    [else #f])]
                 [else #f]))
  #:focusable? #t
  #:role 'combo-box
  #:a11y (hasheq 'value (lambda (el)
                          (define cs (prop-ref el 'choices)) (define i (prop-ref el 'selection))
                          (and i (< -1 i (length cs)) (list-ref cs i)))
                 'states (lambda (el) (if (chooser-open? el) '(expanded) '(collapsed)))
                 'actions (lambda (el)
                            (hasheq 'expand (lambda (el arg) (unless (chooser-open? el) (open-menu! el (owner-call el 'root))))
                                    'collapse (lambda (el arg) (close-menu! el (owner-call el 'root)))
                                    'set-value (lambda (el s)
                                                 (define i (for/first ([c (in-list (prop-ref el 'choices))] [k (in-naturals)]
                                                                       #:when (equal? c s)) k))
                                                 (when i (set-selection! el i)))))))
