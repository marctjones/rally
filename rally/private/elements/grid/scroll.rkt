#lang racket/base
;; What moves the view: the wheel, a cell to show, and the scroll bars; and telling the application which cells are in view.
(require racket/math racket/list "../../base/geom.rkt" "../../tree/element.rkt" "../../runtime/element-services.rkt"
         "../../mechanisms/grid-source.rkt" "../row-viewport.rkt" "../../paint-kit/scroll-bar.rkt" "state.rkt" "table.rkt" "heights.rkt"
         "geometry.rkt")
(provide scroll-rows! scroll-to-x! lay-out grid-view-scroll-to! show-row! show-column! down-bar across-bar bar-press! scrolls)

(define (scroll-rows! el by) (viewport-move! (viewport-of el) (list 'rows by)))
(define (scroll-to-x! el x)
  (define before (exact-round (scroll-x el)))
  (define to (max 0 (min x (most-x el))))
  (define-values (c out) (first-column el to))
  (keep-columns! el c out)
  (unless (= before (exact-round (scroll-x el)))
    (invalidate! el '(paint accessibility))
    (report-scroll! el)))
;; A leaf's layout; the size may be another, or the rows and columns. It goes on with a wheel's notch too.
(define (lay-out el c)
  (viewport-glide-on! el (lambda () (viewport-of el)))
  (element-after-layout! el (lambda () (report-scroll! el)))
  (constraints-clamp c (intrinsic el)))

(define (show-row! el r)
  (define i (- (min r (sub1 (nrows el))) (frozen el)))
  (when (>= i 0) (viewport-move! (viewport-of el) (list 'show (lambda () i)))))
;; As little as shows the whole cell; one wider than the view shows its start.
(define (grid-view-scroll-to! el r c)
  (show-row! el r)
  (show-column! el c))
(define (show-column! el c)
  ;; from start to start + extent, in a view of room at `at`: where the view goes, or #f
  (define (least at room start extent)
    (cond [(or (< start at) (> extent room)) (and (not (= start at)) start)]
          [(> (+ start extent) (+ at room)) (- (+ start extent) room)]
          [else #f]))
  (define x (and (< (sub1 (frozen-columns el)) c (ncols el))
                 (least (scroll-x el) (columns-room el) (- (columns-before el c) (columns-before el (frozen-columns el))) (col-w el c))))
  (when x (scroll-to-x! el x)))

;; The bars, each beside what scrolls. A page is what fits less a little of what was in view: a row down the side, a column's width along the bottom.
(define (part-of n of) (if (zero? of) 0 (/ n of)))
(define (down-bar el)
  (viewport-bar el (lambda () (viewport-of el)) #:shown? (lambda () (bar-down? el))
                (lambda (v way)
                  (define-values (i _shift) (viewport-place v))
                  (list 'rows (* way (max 1 (sub1 (page-rows el i way))))))))
(define (across-bar el)
  (define (track) (columns-room el))
  (define (page) (max (/ (columns-room el) 2) (- (columns-room el) (property el 'column-width))))
  (scroll-bar 'horizontal track
              (lambda ()
                (and (bar-across? el)
                     (scroll-thumb (track) (columns-room el) (- (columns-before el (ncols el)) (columns-before el (frozen-columns el)))
                                   (or (scroll-bar-dragged el 'horizontal) (part-of (exact-round (scroll-x el)) (most-x el))))))
              (lambda (f) (scroll-to-x! el (* f (most-x el))))
              (lambda (way) (scroll-to-x! el (+ (scroll-x el) (* way (page)))))))
;; For a type's #:scrolls: the rows and the columns that are not frozen
(define (scrolls el)
  (define v (viewport-of el))
  (define at (viewport-seen v))
  (define down (if at (max 0 (* (row-h el) (- (row-viewport-n v) (cdr at)))) 0))
  (define left (+ (view-x el) (body-left el)))
  (bars-scrolling (rect left (body-top el) (columns-room el) (row-viewport-view v))
                  (lambda (dx dy)
                    (unless (zero? dy) (viewport-move! (viewport-of el) (list 'by dy)))
                    (unless (zero? dx) (scroll-to-x! el (+ (scroll-x el) dx))))
                  #:down (down-bar el) #:y (if at (* (car at) down) 0) #:y-max down
                  #:across (across-bar el) #:x (scroll-x el) #:x-max (most-x el)))
;; A press at x y on a bar: -> whether it was (the corner between the two bars is no one's, and taken).
(define (bar-press! el x y)
  (define on-down? (and (bar-down? el) (beside-view? el x)))
  (define on-across? (and (bar-across? el) (>= y (view-h el))))
  (cond [(and on-down? on-across?) #t]
        [on-down? (when (>= y (body-top el)) (scroll-bar-press! el (down-bar el) (- y (body-top el)))) #t]
        [on-across? (when (>= x (body-left el)) (scroll-bar-press! el (across-bar el) (- x (body-left el)))) #t]
        [else #f]))
