#lang racket/base
;; Icons and icon buttons (layer 4; design §11): what a toolbar, a status bar and a panel header are
;; made of. Icons are the Fluent set in icon.rkt, drawn as paths, so they are sharp at any scale.
;;
;;   (icon 'folder #:size 16 #:name "Folder")             an image; decorative unless it has a name
;;   (icon-button 'save #:name "Save" #:on-click ...)      a subtle button: the icon alone, or with
;;                                                         #:text beside it; the name is its tooltip
;;   (icon-button 'text-bold #:name "Bold" #:toggle? #t #:checked? #f #:on-change (lambda (el on?) ...))
;;
;; An icon-only button has no visible text, so it must have a name: assistive technology reads it,
;; and it is the tooltip unless #:tooltip says otherwise. It is a button underneath, so its control
;; theme falls back to the button's ('subtle by default); a toggle shows 'checked in its rules.
(require racket/contract/base racket/math "../geom.rkt" "../gfx.rkt" "../element.rkt" "../root.rkt" "../input.rkt" "../icon.rkt"
         (only-in "../look.rkt" text-size focus-margin)
         "base.rkt" "simple.rkt")
(provide icon icon-class icon?
         (rename-out [icon-button* icon-button]) icon-button-class icon-button?
         draw-icon-button*)

(define-element icon
  #:props (append look-props (props [icon #f paint a11y #:contract (or/c #f symbol?)] [size 16 measure paint #:contract (>/c 0)]))
  #:content 'icon
  #:intrinsic (lambda (el) (size (prop-ref el 'size) (prop-ref el 'size)))
  #:paint (lambda (el g w h)
            (define name (prop-ref el 'icon)) (define s (prop-ref el 'size))
            (when (icon-name? name)
              (draw-icon! g name (floor (/ (- w s) 2)) (floor (/ (- h s) 2)) s
                          (look-ref (element-look el) 'foreground) #:direction (prop-ref el 'direction))))
  #:hit (lambda (el x y) (and (prop-ref el 'tooltip) #t))
  #:role 'image)

(define glyph 16) (define text-gap 6) (define pad-x 8)

;; text: #f for an icon alone.
(define (draw-icon-button* g w h name text look #:focused? [focused? #f] #:direction [direction 'ltr])
  (define bh (look-ref look 'control-height 24))
  (define bx focus-margin) (define bw (- w (* 2 focus-margin)))
  (define by (floor (/ (- h bh) 2)))
  (draw-box* g bx by bw bh look)
  (define font (look-ref look 'font)) (define ink (look-ref look 'foreground))
  (define tw (if text (let-values ([(tw th) (text-size g text font)]) tw) 0))
  (define content (+ glyph (if text (+ text-gap tw) 0)))
  (define x0 (+ bx (floor (/ (- bw content) 2))))
  (define rtl? (eq? direction 'rtl))
  (define ix (if rtl? (- (+ x0 content) glyph) x0))
  (when (icon-name? name) (draw-icon! g name ix (+ by (floor (/ (- bh glyph) 2))) glyph ink #:direction direction))
  (when text
    (define-values (tw th) (text-size g text font))
    (draw-text! g text (if rtl? x0 (+ x0 glyph text-gap)) (+ by (floor (/ (- bh th) 2))) font ink))
  (when focused? (draw-focus-ring* g bx by bw bh look)))

(define (toggle! el)
  (define on? (not (prop-ref el 'checked?)))
  (set-uncontrolled! el 'checked? on?)
  (define f (prop-ref el 'on-change))
  (when f (f on?)))

(define-element icon-button
  #:extends button-class
  #:props (props [icon #f paint a11y #:contract (or/c #f symbol?)] [text #f measure paint a11y] [style-class 'subtle style]
                 [toggle? #f a11y #:contract boolean?] [checked? #f style paint a11y #:contract boolean?] [on-change #f #:contract (callback/c 1)])
  #:content 'icon
  #:intrinsic (lambda (el)
                (define look (element-look el))
                (define bh (look-ref look 'control-height 24))
                (define t (prop-ref el 'text))
                (define tw (if t (let-values ([(w h) (text-size (measure-gfx-for el) t (look-ref look 'font))])
                                   (+ text-gap (exact-ceiling w) (* 2 pad-x) (- glyph bh)))
                               0))
                (size (+ (max bh (+ bh tw)) (* 2 focus-margin)) (+ bh (* 2 focus-margin))))
  #:paint (lambda (el g w h)
            (draw-icon-button* g w h (prop-ref el 'icon) (prop-ref el 'text) (element-look el)
                               #:focused? (and (has-state? el 'focused) (element-enabled? el))
                               #:direction (prop-ref el 'direction)))
  #:on-event (lambda (el e)
               (cond [(and (memq (ev-type e) '(key-down)) (member (ev-key e) '(#\space enter)))
                      (fire! el (make-ev 'click)) #t]
                     [(and (eq? (ev-type e) 'click) (prop-ref el 'toggle?)) (toggle! el) #f]
                     [else #f]))
  #:states (lambda (el) (if (and (prop-ref el 'toggle?) (prop-ref el 'checked?)) '(checked) '()))
  #:role 'button
  #:a11y (hasheq 'role (lambda (el) (if (prop-ref el 'toggle?) 'toggle-button 'button))
                 'states (lambda (el) (if (prop-ref el 'toggle?) (if (prop-ref el 'checked?) '(pressed) '()) '()))
                 'actions (lambda (el)
                            (hasheq (if (prop-ref el 'toggle?) 'toggle 'press)
                                    (lambda (el arg) (fire! el (make-ev 'click)))))))

;; An icon button's tooltip is its name unless it has one of its own, set when the element is made.
(define icon-button*
  (make-keyword-procedure
   (lambda (kws vals . rest)
     (define el (keyword-apply icon-button kws vals rest))
     (when (and (not (prop-ref el 'tooltip)) (prop-ref el 'name) (not (prop-ref el 'text)))
       (set-prop! el 'tooltip (prop-ref el 'name)))
     el)))
