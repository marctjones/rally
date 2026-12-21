#lang racket/base
;; A virtualized list as a Rally element (layer 4; design §6 "virtual-stack" and §11): any number
;; of rows of one height, of which only those in view are ever measured or drawn, so 100,000 rows
;; cost what 30 do. Rows are drawn by the list's painter from #:item; a row is not an element of
;; its own in this first version (recycled row elements come with templates, M2).
;;
;;   (list-view #:count 100000 #:item (lambda (i) (format "Row ~a" i))
;;              #:selected 0 #:on-select (lambda (el i) ...))
;;   (list-view-scroll-to! el i)   make row i visible
;;
;; Keys: Up, Down, Page Up, Page Down, Home, End move the selection; the wheel scrolls; a click
;; selects. The scroll offset is a whole number of rows, so no row's text is ever cut by the clip.
(require racket/contract/base racket/math "../geom.rkt" "../gfx.rkt" "../element.rkt" "../root.rkt" "../input.rkt"
         (only-in "../look.rkt" text-size fit-text focus-margin)
         "base.rkt" (only-in "simple.rkt" draw-focus-ring*))
(provide list-view list-view-class list-view? list-view-scroll-to! list-view-top list-view-visible-rows
         draw-list-view*)

(define (top el) (hash-ref (element-data el) 'top 0))
(define (list-view-top el) (top el))
(define (row-h el) (prop-ref el 'row-height))
(define (rows-in-view el) (max 1 (quotient (exact-floor (rect-h (element-bounds el))) (row-h el))))
(define (list-view-visible-rows el) (rows-in-view el))
(define (count el) (prop-ref el 'count))

(define (set-top! el t)
  (define t* (max 0 (min t (max 0 (- (count el) (rows-in-view el))))))
  (unless (= t* (top el))
    (hash-set! (element-data el) 'top t*)
    (invalidate! el '(paint a11y))))
(define (list-view-scroll-to! el i)
  (cond [(< i (top el)) (set-top! el i)]
        [(>= i (+ (top el) (rows-in-view el))) (set-top! el (add1 (- i (rows-in-view el))))]))

(define (select! el i)
  (define n (count el))
  (when (positive? n)
    (define i* (max 0 (min (sub1 n) i)))
    (list-view-scroll-to! el i*)
    (unless (eqv? i* (prop-ref el 'selected))
      (set-uncontrolled! el 'selected i*)
      (define f (prop-ref el 'on-select))
      (when f (f i*)))))

;; look: the list's box and row text; sel-look: the 'selected-row part.
(define (draw-list-view* g w h top n row-h item selected look sel-look #:focused? [focused? #f])
  (define font (look-ref look 'font))
  (define bg (look-ref look 'background))
  (when bg (fill-rect! g bg 0 0 w h))
  (define pad 8)
  (for ([i (in-range top (min n (+ top (quotient (exact-floor h) row-h))))])
    (define y (* (- i top) row-h))
    (define sel? (eqv? i selected))
    (when sel? (fill-rect! g (look-ref sel-look 'background) 0 y w row-h))
    (define s (fit-text g (item i) (- w (* 2 pad)) font))
    (define-values (tw th) (text-size g s font))
    (draw-text! g s pad (+ y (floor (/ (- row-h th) 2))) font
                (look-ref (if sel? sel-look look) 'foreground)))
  (when (look-ref look 'border)
    (stroke-rect! g (look-ref look 'border) 1 0.5 0.5 (- w 1) (- h 1)))
  (when focused? (draw-focus-ring* g 1 1 (- w 2) (- h 2) look)))

(define (on-event el e)
  (define sel (or (prop-ref el 'selected) -1))
  (case (ev-type e)
    [(key-down)
     (case (ev-key e)
       [(down) (select! el (add1 sel)) #t]
       [(up) (select! el (max 0 (sub1 sel))) #t]
       [(page-down next) (select! el (+ (max sel 0) (rows-in-view el))) #t]
       [(page-up prior) (select! el (- (max sel 0) (rows-in-view el))) #t]
       [(home) (select! el 0) #t]
       [(end) (select! el (sub1 (count el))) #t]
       [else #f])]
    [(wheel) (set-top! el (+ (top el) (exact-round (/ (ev-dy e) 1)))) #t]
    [(pointer-down)
     (define i (+ (top el) (quotient (exact-floor (max 0 (ev-y e))) (row-h el))))
     (when (< i (count el)) (select! el i))
     #t]
    [else #f]))

(define-element list-view
  #:props (append look-props
                  (props [count 0 paint a11y #:contract exact-nonnegative-integer?] [item number->string paint a11y] [row-height 24 measure paint]
                         [selected #f paint a11y] [on-select #f #:contract (callback/c 1)]))
  #:intrinsic (lambda (el) (size 160 (* 8 (row-h el))))
  #:paint (lambda (el g w h)
            (draw-list-view* g w h (top el) (count el) (row-h el) (prop-ref el 'item) (prop-ref el 'selected)
                             (element-look el) (element-look el 'selected-row)
                             #:focused? (and (has-state? el 'focused) (element-enabled? el))))
  #:on-event on-event
  #:focusable? #t
  #:role 'list
  #:a11y (hasheq 'value (lambda (el) (prop-ref el 'selected))))
