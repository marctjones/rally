#lang racket/base
;; Bringing something into view, whatever it is scrolled away in (layer 2; docs/DESIGN.md §7): the one way there is, for the focus and
;; for assistive technology.
;;
;;   (bring-into-view! el [r])   scrolls each element around el that scrolls, the nearest first, by as little as shows r, a rectangle in
;;                               el's coordinates; without it, all of el
;;   (scrolled-by? el)           whether el is in something that scrolls
;;   (element-scrolling el)      el's own scrolling (tree/scrolling.rkt), or #f
;;   (reveal-by view r by!)      what a scrolling's reveal! does: (by! dx dy) with how far r is outside view. Both in the same coordinates
(require "../base/contract.rkt" "../base/geom.rkt" "../tree/element.rkt" "../tree/scrolling.rkt")
(provide (contract-out [bring-into-view! (->* (element?) (rect?) void?)]
                       [scrolled-by? (-> element? boolean?)]
                       [element-scrolling (-> element? (or/c #f scrolling?))]
                       [reveal-by (-> rect? rect? (-> real? real? any) void?)]))

(define (element-scrolling el)
  (define t (element-type el))
  (and (element-type-scrolls t) (call-hook el semantics scrolls element-type-scrolls #f #:check (lambda (v) (or (not v) (scrolling? v))))))
(define (scrolled-by? el)
  (let up ([a (element-parent el)]) (and a (or (and (element-type-scrolls (element-type a)) #t) (up (element-parent a))))))

(define (bring-into-view! el [r (let ([b (element-bounds el)]) (rect 0 0 (rect-w b) (rect-h b)))])
  (let up ([a (element-parent el)])
    (when a
      (define s (element-scrolling a))
      (when s
        ;; where they are now: what is nearer has scrolled already
        (define in (element-absolute-bounds el)) (define at (element-absolute-bounds a))
        ((scrolling-reveal! s) (rect-translate r (- (rect-x in) (rect-x at)) (- (rect-y in) (rect-y at)))))
      (up (element-parent a)))))

(define (reveal-by view r by!)
  (define (toward lo hi view-lo view-hi)
    (cond [(<= lo view-lo view-hi hi) 0]                 ; it fills the view
          [(< lo view-lo) (- lo view-lo)]
          [(> hi view-hi) (min (- hi view-hi) (- lo view-lo))]
          [else 0]))
  (define dx (toward (rect-x r) (rect-right r) (rect-x view) (rect-right view)))
  (define dy (toward (rect-y r) (rect-bottom r) (rect-y view) (rect-bottom view)))
  (unless (and (zero? dx) (zero? dy)) (by! dx dy))
  (void))
