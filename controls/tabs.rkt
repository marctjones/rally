#lang racket/base
;; Tabs (layer 4; design §11): a strip of labels over one page at a time. The strip is one stop in the
;; Tab order; Left and Right (mirrored right to left), Home and End choose a tab and show its page at
;; once (the WAI-ARIA tabs pattern with automatic activation). A click on a label chooses it.
;;
;;   (tabs (list (tab "Library" library-panel) (tab "Outline" (lambda () (outline-panel)) #:icon 'document))
;;         #:selected 0 #:on-change (lambda (el i) ...))
;;
;; A page is an element, or a thunk that makes it the first time its tab is chosen; a made page is
;; kept, so its state (scroll, selection) survives switching. Control theme parts: 'selected-tab,
;; 'hover-tab (label colours and backgrounds), 'indicator (the selected tab's accent underline).
(require racket/contract/base racket/list racket/math "../geom.rkt" "../gfx.rkt" "../element.rkt" "../layout.rkt" "../root.rkt"
         "../input.rkt" "../icon.rkt" (only-in "../a11y.rkt" vnode)
         (only-in "../look.rkt" text-size focus-margin)
         "base.rkt" (only-in "simple.rkt" draw-focus-ring*))
(provide (rename-out [tabs* tabs]) tabs-class tabs? tab tab? tab-label tabs-page draw-tab-strip*)

(struct tab-entry (label page icon))
(define (tab label page #:icon [icon #f]) (tab-entry label page icon))
(define (tab? v) (tab-entry? v))
(define (tab-label t) (tab-entry-label t)) (define (tab-page t) (tab-entry-page t)) (define (tab-icon t) (tab-entry-icon t))

(define pad-x 12) (define icon-gap 6) (define glyph 16)
(define (strip-h el) (+ (look-ref (element-look el) 'control-height 24) 8))

;; Each label's start and width along the strip.
(define (spans g tabs font)
  (let loop ([ts tabs] [x 4] [acc '()])
    (if (null? ts)
        (reverse acc)
        (let*-values ([(t) (car ts)]
                      [(tw th) (text-size g (tab-label t) font)]
                      [(w) (+ (* 2 pad-x) (exact-ceiling tw) (if (tab-icon t) (+ glyph icon-gap) 0))])
          (loop (cdr ts) (+ x w) (cons (cons x w) acc))))))

(define (draw-tab-strip* g w h tabs selected hover looks #:focused? [focused? #f] #:direction [direction 'ltr])
  (define look (hash-ref looks 'look))
  (define font (look-ref look 'font))
  (define rtl? (eq? direction 'rtl))
  (define bg (look-ref look 'background))
  (when bg (fill-rect! g bg 0 0 w h))
  (define line (look-ref look 'border))
  (when line (fill-rect! g line 0 (- h 1) w 1))
  (for ([t (in-list tabs)] [sp (in-list (spans g tabs font))] [i (in-naturals)])
    (define sel? (eqv? i selected)) (define hov? (and (eqv? i hover) (not sel?)))
    (define tl (hash-ref looks (cond [sel? 'selected-tab] [hov? 'hover-tab] [else 'look])))
    (define x (if rtl? (- w (car sp) (cdr sp)) (car sp))) (define tw (cdr sp))
    (define tbg (and (or sel? hov?) (look-ref tl 'background)))
    (when tbg (fill-rounded-rect! g tbg x 4 tw (- h 8) (max 0.01 (look-ref look 'radius 0))))
    (define ink (look-ref tl 'foreground))
    (define-values (lw lh) (text-size g (tab-label t) font))
    (define content (+ (exact-ceiling lw) (if (tab-icon t) (+ glyph icon-gap) 0)))
    (define cx (+ x (floor (/ (- tw content) 2))))
    (define-values (ix lx) (if rtl? (values (- (+ cx content) glyph) cx) (values cx (+ cx (if (tab-icon t) (+ glyph icon-gap) 0)))))
    (when (and (tab-icon t) (icon-name? (tab-icon t)))
      (draw-icon! g (tab-icon t) ix (floor (/ (- h glyph) 2)) glyph ink #:direction direction))
    (draw-text! g (tab-label t) lx (floor (/ (- h lh) 2)) (look-ref tl 'font font) ink)
    (when sel?
      (define bar (look-ref (hash-ref looks 'indicator) 'background))
      (define bw (min 16 (- tw 8)))
      (when bar (fill-rounded-rect! g bar (+ x (floor (/ (- tw bw) 2))) (- h 4) bw 3 1.5)))
    (when (and sel? focused?) (draw-focus-ring* g (+ x 1) 5 (- tw 2) (- h 10) look))))

(define (tabs-of el) (prop-ref el 'tabs))
(define (pages el) (hash-ref! (element-data el) 'pages make-hasheqv))

;; The page for tab i, made on first use.
(define (tabs-page el i)
  (define t (list-ref (tabs-of el) i))
  (hash-ref! (pages el) i (lambda () (let ([p (tab-page t)]) (if (procedure? p) (p) p)))))

(define (show! el)
  (define i (prop-ref el 'selected))
  (define ts (tabs-of el))
  (hash-set! (element-data el) 'shown i)
  (set-children! el (if (and i (< -1 i (length ts))) (list (tabs-page el i)) '()))
  (invalidate! el '(measure paint a11y)))

(define (choose! el i)
  (define n (length (tabs-of el)))
  (when (positive? n)
    (define i* (max 0 (min (sub1 n) i)))
    (unless (eqv? i* (prop-ref el 'selected))
      (set-uncontrolled! el 'selected i*)
      (show! el)
      (define f (prop-ref el 'on-change))
      (when f (f i*)))))

(define (tab-at el x y)
  (and (< y (strip-h el))
       (let* ([w (rect-w (element-bounds el))]
              [x* (if (eq? (prop-ref el 'direction) 'rtl) (- w x) x)])
         (for/first ([sp (in-list (spans (measure-gfx-for el) (tabs-of el) (look-ref (element-look el) 'font)))]
                     [i (in-naturals)]
                     #:when (<= (car sp) x* (+ (car sp) (cdr sp))))
           i))))

(define (looks-of el)
  (hasheq 'look (element-look el) 'selected-tab (element-look el 'selected-tab)
          'hover-tab (element-look el 'hover-tab) 'indicator (element-look el 'indicator)))

(define-element tabs
  #:props (append look-props (props [tabs '() measure paint a11y #:contract (listof tab?)] [selected 0 paint a11y #:contract (or/c #f exact-nonnegative-integer?)] [on-change #f #:contract (callback/c 1)]))
  #:content 'tabs
  #:intrinsic (lambda (el)
                (define sh (strip-h el))
                (define page (and (pair? (element-children el)) (intrinsic-size (car (element-children el)))))
                (define strip-w (for/sum ([sp (in-list (spans (measure-gfx-for el) (tabs-of el) (look-ref (element-look el) 'font)))])
                                  (cdr sp)))
                (size (max (+ strip-w 8) (if page (size-w page) 0)) (+ sh (if page (size-h page) 0))))
  #:layout (lambda (el c)
             ;; 'selected set from outside (a binding): show its page now
             (unless (eqv? (hash-ref (element-data el) 'shown #f) (prop-ref el 'selected)) (show! el))
             (define sh (strip-h el))
             (define w (if (infinite? (bc-max-w c)) (size-w ((eclass-intrinsic (element-class el)) el)) (bc-max-w c)))
             (define h (if (infinite? (bc-max-h c)) (size-h ((eclass-intrinsic (element-class el)) el)) (bc-max-h c)))
             (for ([k (in-list (element-children el))])
               (layout-child! k (tight w (max 0 (- h sh))))
               (place-child! k 0 sh))
             (size w h))
  #:paint (lambda (el g w h)
            (draw-tab-strip* g w (strip-h el) (tabs-of el) (prop-ref el 'selected)
                             (hash-ref (element-data el) 'hover #f) (looks-of el)
                             #:focused? (and (has-state? el 'focused) (element-enabled? el))
                             #:direction (prop-ref el 'direction)))
  ;; the strip is the tabs' own; a page's elements take the pointer below it
  #:hit (lambda (el x y) (< y (strip-h el)))
  #:on-event (lambda (el e)
               (define rtl? (eq? (prop-ref el 'direction) 'rtl))
               (define i (or (prop-ref el 'selected) 0))
               (case (ev-type e)
                 [(key-down)
                  (define k (let ([k (ev-key e)]) (if rtl? (case k [(left) 'right] [(right) 'left] [else k]) k)))
                  (case k
                    [(right) (choose! el (modulo (add1 i) (length (tabs-of el)))) #t]
                    [(left) (choose! el (modulo (sub1 i) (length (tabs-of el)))) #t]
                    [(home) (choose! el 0) #t]
                    [(end) (choose! el (sub1 (length (tabs-of el)))) #t]
                    [else #f])]
                 [(pointer-down)
                  (define j (tab-at el (ev-x e) (ev-y e)))
                  (when j (choose! el j))
                  #t]
                 [(pointer-move)
                  (define j (tab-at el (ev-x e) (ev-y e)))
                  (unless (eqv? j (hash-ref (element-data el) 'hover #f))
                    (hash-set! (element-data el) 'hover j) (invalidate! el '(paint)))
                  #f]
                 [(pointer-leave) (hash-set! (element-data el) 'hover #f) (invalidate! el '(paint)) #f]
                 [else #f]))
  ;; the strip has the focus, not the page: a focusable page child is reached with Tab
  #:focusable? #t
  #:role 'tab-list
  #:a11y (hasheq
          'children (lambda (el)
                      (define w (rect-w (element-bounds el))) (define sh (strip-h el))
                      (define ts (tabs-of el)) (define rtl? (eq? (prop-ref el 'direction) 'rtl))
                      (for/list ([t (in-list ts)] [sp (in-list (spans (measure-gfx-for el) ts (look-ref (element-look el) 'font)))]
                                 [i (in-naturals)])
                        (vnode i 'tab (tab-label t)
                               #:bounds (rect (if rtl? (- w (car sp) (cdr sp)) (car sp)) 0 (cdr sp) sh)
                               #:states (if (eqv? i (prop-ref el 'selected)) '(selected) '())
                               #:actions (hasheq 'select (lambda (arg) (choose! el i)))
                               #:position (add1 i) #:set-size (length ts))))
          'active (lambda (el) (prop-ref el 'selected))))

;; The constructor shows the selected tab's page at once, so the tree is whole before the first frame.
(define tabs*
  (make-keyword-procedure
   (lambda (kws vals . rest)
     (define el (keyword-apply tabs kws vals rest))
     (show! el)
     el)))
