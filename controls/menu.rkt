#lang racket/base
;; Menus (layer 4; design §11, Tier 1): the list of commands a context menu shows. An element's
;; 'context-menu property builds one, and the root opens it at the pointer (root.rkt):
;;
;;   (button "Copy" #:context-menu (lambda (el e) (menu (list (menu-item "Copy" copy!)
;;                                                            menu-separator
;;                                                            (menu-item "Paste" paste! #:enabled? #f)))))
;;
;;   (menu-item label action #:enabled? #t #:shortcut #f)   action: a thunk, run after the menu closes
;;   menu-separator
;;   (menu items #:on-close thunk)                         the element
;;
;; Keyboard: Up and Down move over the enabled items (wrapping), Home and End, a letter jumps to the
;; next item starting with it, Enter or Space runs the highlighted one, Escape closes (the root's).
;; Pointer: moving highlights, a click runs. Control theme parts: 'highlight, 'shortcut, 'disabled.
(require racket/contract/base racket/list racket/math racket/string "../geom.rkt" "../gfx.rkt" "../element.rkt" "../root.rkt" "../input.rkt"
         (only-in "../look.rkt" text-size fit-text)
         "base.rkt" (only-in "../a11y.rkt" vnode))
(provide menu menu-class menu? (rename-out [make-menu-item menu-item]) menu-item? menu-item-label
         menu-item-enabled? menu-separator menu-highlight draw-menu*)

(struct menu-item (label action enabled? shortcut) #:transparent)
(define (make-menu-item label action #:enabled? [enabled? #t] #:shortcut [shortcut #f])
  (menu-item label action enabled? shortcut))
(define menu-separator 'separator)
(define (item? v) (menu-item? v))

(define pad 4) (define sep-h 9) (define inset-x 12) (define shortcut-gap 24)
(define (row-height look) (+ (look-ref look 'control-height 24) 4))

;; Each entry's top and height, from the look.
(define (rows items look)
  (define h (row-height look))
  (let loop ([items items] [y pad] [acc '()])
    (if (null? items)
        (reverse acc)
        (let ([eh (if (item? (car items)) h sep-h)])
          (loop (cdr items) (+ y eh) (cons (list (car items) y eh) acc))))))

(define (draw-menu* g w h items highlight look hl-look sc-look dis-look)
  (define font (look-ref look 'font))
  (define r (look-ref look 'radius 0))
  (gfx-set-smoothing! g 'smoothed)
  (fill-rounded-rect! g (look-ref look 'background) 0 0 w h r)
  (stroke-rounded-rect! g (look-ref look 'border) 1 0.5 0.5 (- w 1) (- h 1) r)
  (gfx-set-smoothing! g 'aligned)
  (for ([row (in-list (rows items look))] [i (in-naturals)])
    (define-values (it y rh) (apply values row))
    (cond
      [(item? it)
       (define hl? (eqv? i highlight))
       (when hl? (fill-rounded-rect! g (look-ref hl-look 'background) pad y (- w (* 2 pad)) rh 4))
       (define ink (look-ref (cond [(not (menu-item-enabled? it)) dis-look] [hl? hl-look] [else look]) 'foreground))
       (define sc (menu-item-shortcut it))
       (define sc-w (if sc (let-values ([(sw sh) (text-size g sc font)]) (exact-ceiling sw)) 0))
       (define shown (fit-text g (menu-item-label it) (- w (* 2 inset-x) (if sc (+ sc-w shortcut-gap) 0)) font))
       (define-values (tw th) (text-size g shown font))
       (define ty (floor (+ y (/ (- rh th) 2))))
       (draw-text! g shown inset-x ty font ink)
       (when sc
         (draw-text! g sc (- w inset-x sc-w) ty font
                     (look-ref (if (menu-item-enabled? it) (if hl? hl-look sc-look) dis-look) 'foreground)))]
      [else (fill-rect! g (look-ref look 'border) pad (+ y (quotient sep-h 2)) (- w (* 2 pad)) 1)])))

;; ---- behaviour ------------------------------------------------------------------------------------

(define (menu-highlight el) (hash-ref (element-data el) 'highlight #f))
(define (items-of el) (prop-ref el 'items))
(define (enabled-index? el i)
  (define it (and i (< -1 i (length (items-of el))) (list-ref (items-of el) i)))
  (and (item? it) (menu-item-enabled? it)))
(define (set-highlight! el i)
  (unless (eqv? i (menu-highlight el))
    (hash-set! (element-data el) 'highlight i)
    (invalidate! el '(paint a11y))))

;; The next enabled item from i in direction d, wrapping; #f when there is none.
(define (step el i d)
  (define n (length (items-of el)))
  (for/first ([k (in-range 1 (add1 n))]
              #:when (enabled-index? el (modulo (+ (or i (if (> d 0) -1 n)) (* d k)) n)))
    (modulo (+ (or i (if (> d 0) -1 n)) (* d k)) n)))

(define (row-at el y)
  (for/first ([row (in-list (rows (items-of el) (element-look el)))] [i (in-naturals)]
              #:when (and (<= (cadr row) y) (< y (+ (cadr row) (caddr row)))))
    i))

(define (close! el)
  (define r ((element-owner (element-root el)) 'root))
  (root-close-overlay! r el)
  (define f (prop-ref el 'on-close)) (when f (f)))

(define (run! el i)
  (when (enabled-index? el i)
    (define it (list-ref (items-of el) i))
    (close! el)
    ((menu-item-action it))))

(define (type-ahead el ch)
  (define n (length (items-of el)))
  (define from (or (menu-highlight el) -1))
  (for/first ([k (in-range 1 (add1 n))]
              #:when (let* ([j (modulo (+ from k) n)] [it (list-ref (items-of el) j)])
                       (and (enabled-index? el j)
                            (string-prefix? (string-downcase (menu-item-label it)) (string (char-downcase ch))))))
    (modulo (+ from k) n)))

(define-element menu
  #:props (append look-props (props [items '() measure paint a11y] [on-close #f #:contract (callback/c 0)]))
  #:content 'items
  #:intrinsic (lambda (el)
                (define look (element-look el))
                (define font (look-ref look 'font))
                (define g (measure-gfx-for el))
                (define widest
                  (for/fold ([m 0]) ([it (in-list (items-of el))] #:when (item? it))
                    (define-values (lw lh) (text-size g (menu-item-label it) font))
                    (define sw (if (menu-item-shortcut it)
                                   (let-values ([(w h) (text-size g (menu-item-shortcut it) font)]) (+ w shortcut-gap))
                                   0))
                    (max m (+ lw sw))))
                (define rs (rows (items-of el) look))
                (size (max 120 (exact-ceiling (+ widest (* 2 inset-x))))
                      (+ pad (if (null? rs) 0 (let ([l (last rs)]) (+ (cadr l) (caddr l)))))))
  #:paint (lambda (el g w h)
            (draw-menu* g w h (items-of el) (menu-highlight el) (element-look el)
                        (element-look el 'highlight) (element-look el 'shortcut) (element-look el 'disabled)))
  #:on-event (lambda (el e)
               (case (ev-type e)
                 [(pointer-move)
                  (define i (row-at el (ev-y e)))
                  (set-highlight! el (and (enabled-index? el i) i)) #t]
                 [(click) (run! el (row-at el (ev-y e))) #t]
                 [(key-down)
                  (define k (ev-key e))
                  (case k
                    [(down) (set-highlight! el (step el (menu-highlight el) 1)) #t]
                    [(up) (set-highlight! el (step el (menu-highlight el) -1)) #t]
                    [(home) (set-highlight! el (step el #f 1)) #t]
                    [(end) (set-highlight! el (step el #f -1)) #t]
                    [(enter #\space) (run! el (menu-highlight el)) #t]
                    [else
                     (cond [(and (char? k) (char-alphabetic? k))
                            (define j (type-ahead el k))
                            (when j (set-highlight! el j))
                            #t]
                           [else #f])])]
                 [else #f]))
  #:focusable? #t
  #:role 'menu
  ;; each item is a node with its label, shortcut and press; separators are not nodes
  #:a11y (hasheq
          'children (lambda (el)
                      (define w (rect-w (element-bounds el)))
                      (define rs (filter (lambda (row) (item? (car row))) (rows (items-of el) (element-look el))))
                      (define index (for/hasheq ([it (in-list (items-of el))] [i (in-naturals)]) (values it i)))
                      (for/list ([row (in-list rs)] [k (in-naturals)])
                        (define it (car row)) (define i (hash-ref index it))
                        (vnode i 'menu-item (menu-item-label it) #:bounds (rect 0 (cadr row) w (caddr row))
                               #:states (append (if (menu-item-enabled? it) '() '(disabled))
                                                (if (eqv? i (menu-highlight el)) '(selected) '()))
                               #:actions (if (menu-item-enabled? it) (hasheq 'press (lambda (arg) (run! el i))) (hasheq))
                               #:shortcut (menu-item-shortcut it)
                               #:position (add1 k) #:set-size (length rs))))
          'active (lambda (el) (menu-highlight el))))

