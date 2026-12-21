#lang racket/base
;; The toolbar (layer 4; design §11): a row of controls, usually icon buttons, that is one stop in the
;; Tab order. Tab enters it at the control last used (the first at the start) and leaves it; Left and
;; Right (Up and Down when it is vertical) move between its controls, wrapping, and Home and End go to
;; the ends: the WAI-ARIA toolbar pattern. A status bar is a toolbar with the 'status style class.
;;
;;   (toolbar (icon-button 'save #:name "Save") (icon-button 'search #:name "Find") #:name "Main")
;;   (toolbar-separator)                 a thin divider between groups
(require racket/list "../geom.rkt" "../gfx.rkt" "../element.rkt" "../layout.rkt" "../root.rkt" "../input.rkt"
         "base.rkt")
(provide toolbar toolbar-class toolbar? toolbar-separator toolbar-separator-class toolbar-separator?)

(define-element toolbar-separator
  #:props (append look-props (props [orientation 'vertical measure paint]))
  #:intrinsic (lambda (el) (if (eq? (prop-ref el 'orientation) 'vertical) (size 9 16) (size 16 9)))
  #:paint (lambda (el g w h)
            (define c (look-ref (element-look el) 'border))
            (if (eq? (prop-ref el 'orientation) 'vertical)
                (fill-rect! g c (floor (/ w 2)) 4 1 (max 0 (- h 8)))
                (fill-rect! g c 4 (floor (/ h 2)) (max 0 (- w 8)) 1)))
  #:role 'splitter)

(define (items el)
  (filter (lambda (k) (and (element-focusable? k) (element-visible? k)))
          (element-descendants el)))
(define (root-of el) ((element-owner (element-root el)) 'root))

;; Only one item is in the Tab order: the one last focused, or the first.
(define (current el)
  (define its (items el))
  (define last-one (hash-ref (element-data el) 'current #f))
  (if (and last-one (memq last-one its)) last-one (and (pair? its) (car its))))

(define (move! el from d)
  (define its (items el))
  (when (pair? its)
    (define i (or (index-of its from eq?) 0))
    (define j (case d [(home) 0] [(end) (sub1 (length its))] [else (modulo (+ i d) (length its))]))
    (root-focus! (root-of el) (list-ref its j))))

(define (on-event el e)
  (case (ev-type e)
    [(focus)
     ;; the focus arrived inside: remember where; skip the others in Tab order
     (define r (root-of el))
     (define f (root-focused r))
     (when (and f (memq el (element-ancestors f))) (hash-set! (element-data el) 'current f))
     #f]
    [(key-down)
     (define r (root-of el))
     (define f (root-focused r))
     (define v? (eq? (prop-ref el 'orientation) 'vertical))
     (define rtl? (eq? (prop-ref el 'direction) 'rtl))
     (define k (ev-key e))
     (define next (if v? 'down (if rtl? 'left 'right)))
     (define prev (if v? 'up (if rtl? 'right 'left)))
     (cond
       [(not (and f (memq el (element-ancestors f)))) #f]
       [(eq? k next) (move! el f 1) #t]
       [(eq? k prev) (move! el f -1) #t]
       [(eq? k 'home) (move! el f 'home) #t]
       [(eq? k 'end) (move! el f 'end) #t]
       [else #f])]
    [else #f]))

(define-element toolbar
  #:extends stack-class
  #:props (append look-props
                  (props [orientation 'horizontal measure] [gap 2 measure] [padding 4 measure] [align 'center measure]))
  #:paint (lambda (el g w h)
            (define look (element-look el))
            (define bg (look-ref look 'background))
            (when bg (fill-rect! g bg 0 0 w h))
            (define line (look-ref look 'border))
            (when line (fill-rect! g line 0 (if (eq? (prop-ref el 'style-class) 'status) 0 (- h 1)) w 1)))
  #:on-event on-event
  #:role 'toolbar
  ;; 'tab-stop: Tab stops only at the toolbar's current item (root.rkt's focus order asks)
  #:a11y (hasheq 'states (lambda (el) (if (eq? (prop-ref el 'orientation) 'vertical) '(vertical) '(horizontal)))
                 'tab-stop (lambda (el k) (eq? k (current el)))))

