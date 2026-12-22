#lang racket/base
;; A vertical scroll view as a Rally element (layer 4; design §6's scroll panel): one child, laid
;; out at the view's width (less the scroll bar's gutter when it needs one) and its own height,
;; shown through the view, which clips it. The wheel scrolls; the focus moving to an element
;; hidden in it scrolls that element into view. The bar is drawn over the gutter, in the look's
;; border colour; its thumb is dragged, and a press beside the thumb goes a view at a time, and on
;; while it is held (private/scroll-bar.rkt, shared with the text view).
;;
;;   (scroll-area #:grow 1 content)    (scroll-area-offset el)  (scroll-area-scroll-to! el y)
(require racket/contract/base racket/math racket/list "../geom.rkt" "../gfx.rkt" "../private/element.rkt" "../layout.rkt"
         "../root.rkt" "../input.rkt" "../controls/base.rkt" "../private/scroll-bar.rkt")
(provide scroll-area scroll-area-type
         (contract-out
          [scroll-area? (-> any/c boolean?)]
          [scroll-area-offset (-> scroll-area? real?)]
          [scroll-area-scroll-to! (-> scroll-area? real? any)]))

(define gutter 10)
(define wheel-step 16)

(define (offset el) (hash-ref (element-data el) 'offset 0))
(define (scroll-area-offset el) (offset el))
(define (content el) (let ([cs (element-children el)]) (and (pair? cs) (car cs))))
(define (content-h el) (let ([c (content el)]) (if c (size-h (element-size c)) 0)))
(define (max-offset el) (max 0 (- (content-h el) (rect-h (element-bounds el)))))

(define (scroll-area-scroll-to! el y)
  (define y* (max 0 (min (exact-round y) (max-offset el))))
  (unless (= y* (offset el))
    (hash-set! (element-data el) 'offset y*)
    (invalidate! el '(measure paint accessibility))))

(define (scroll-layout el c)
  (define kid (content el))
  (define w (bc-max-w c)) (define h (bc-max-h c))
  (cond
    [(not kid) (bc-constrain c (size 0 0))]
    [else
     ;; laid out first without the gutter; again with it when the content turns out taller
     (define s0 (layout-child! kid (bc w w 0 +inf.0)))
     (define bar? (and (< h +inf.0) (> (size-h s0) h)))
     (define s (if bar? (layout-child! kid (bc (- w gutter) (- w gutter) 0 +inf.0)) s0))
     (define outer (bc-constrain c (size w (if (< h +inf.0) h (size-h s)))))
     (hash-set! (element-data el) 'bar? bar?)
     (define off (exact-round (max 0 (min (offset el) (max 0 (- (size-h s) (size-h outer)))))))
     (hash-set! (element-data el) 'offset off)
     (place-child! kid 0 (- off))
     outer]))

;; The element's bar, for private/scroll-bar.rkt. While the thumb is held it is where the pointer has
;; it, not where the offset, a whole number of pixels, would put it.
(define (bar-of el)
  (define (view-h) (rect-h (element-bounds el)))
  (scroll-bar 'vertical view-h
              (lambda ()
                (and (hash-ref (element-data el) 'bar? #f)
                     (scroll-thumb (view-h) (view-h) (content-h el)
                                   (or (scroll-bar-dragged el) (/ (offset el) (max 1 (max-offset el)))))))
              (lambda (fraction) (scroll-area-scroll-to! el (* fraction (max-offset el))))
              (lambda (way) (scroll-area-scroll-to! el (+ (offset el) (* way (max wheel-step (- (view-h) (* 2 wheel-step)))))))))

(define (scroll-paint el g w h)
  (define place ((scroll-bar-place (bar-of el))))
  (when place
    (fill-rounded-rect! g (hash-ref (element-look el) 'border) (- w gutter -3) (+ (car place) 2) 4 (- (cdr place) 4) 2)))

(define (on-event el e)
  (case (event-type e)
    [(wheel) (scroll-area-scroll-to! el (+ (offset el) (* wheel-step (wheel-event-dy e)))) #t]
    ;; a press on the bar: the gutter is the area's own, its child is laid out beside it
    [(pointer-down)
     (cond [(and (eq? (pointer-event-button e) 'left) (hash-ref (element-data el) 'bar? #f)
                 (>= (event-x e) (- (rect-w (element-bounds el)) gutter)))
            (scroll-bar-press! el (bar-of el) (event-y e))
            #t]
           [else #f])]
    [(pointer-move) (and (has-state? el 'pressed) (scroll-bar-move! el (bar-of el) (event-y e)))]
    [(pointer-up pointer-cancel) (when (scroll-bar-release! el) (invalidate! el '(paint))) #f]
    [(focus)
     ;; the focused element: reveal it (the event bubbles here from it)
     (define r ((element-owner (element-root el)) 'root))
     (define f (and r (root-focused r)))
     (when (and f (memq el (element-ancestors f)))
       (define fb (element-absolute-bounds f)) (define vb (element-absolute-bounds el))
       (cond [(< (rect-y fb) (rect-y vb)) (scroll-area-scroll-to! el (- (offset el) (- (rect-y vb) (rect-y fb))))]
             [(> (rect-bottom fb) (rect-bottom vb))
              (scroll-area-scroll-to! el (+ (offset el) (- (rect-bottom fb) (rect-bottom vb))))]))
     #f]
    [else #f]))

(define-element scroll-area
  #:properties (append look-properties (properties [clip-children? #t paint]))
  #:intrinsic (lambda (el) (let ([k (content el)]) (if k (size (+ (size-w (intrinsic-size k)) gutter) 60) (size 0 0))))
  #:layout scroll-layout
  #:paint scroll-paint
  #:on-event on-event
  #:role 'scroll-area)
