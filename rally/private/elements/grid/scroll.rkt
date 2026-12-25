#lang racket/base
;; What moves the view: the wheel, a cell to show, and the scroll bars; and telling the application which cells are in view.
(require racket/math racket/list "../../base/geom.rkt" "../../tree/element.rkt" "../../runtime/element-services.rkt"
         "../../mechanisms/grid-source.rkt" "../../base/row-scroll.rkt" "../../paint-kit/scroll-bar.rkt" "state.rkt" "table.rkt" "heights.rkt"
         "geometry.rkt")
(provide scroll-by-y! scroll-rows! scroll-to-x! lay-out grid-view-scroll-to! down-bar across-bar bar-press!)

;; go: the place there is, and row-scroll.rkt's n, height and room -> the place to go to
(define (move-rows! el go)
  (define-values (i0 shift0) (place el))
  (define-values (i shift) (go i0 shift0 (body-n el) (body-height el) (rows-room el)))
  (keep-rows! el (+ (frozen el) i) shift)
  (unless (and (= i i0) (= (exact-round shift) (exact-round shift0)))
    (invalidate! el '(paint accessibility))
    (report-scroll! el)))
(define (scroll-by-y! el dy) (move-rows! el (lambda (i shift n height room) (settle i (+ shift dy) n height room))))
(define (scroll-rows! el by)
  (move-rows! el (lambda (i shift n height room) (if (< (+ i by) 0) (values 0 0) (settle (+ i by) shift n height room)))))
(define (scroll-to-x! el x)
  (define before (exact-round (scroll-x el)))
  (define to (max 0 (min x (most-x el))))
  (define-values (c out) (first-column el to))
  (keep-columns! el c out)
  (unless (= before (exact-round (scroll-x el)))
    (invalidate! el '(paint accessibility))
    (report-scroll! el)))
;; Tells the application which cells are in view, when they are others than it was last told. Before the first layout there
;; are none to speak of.
(define (report-scroll! el)
  (when (and (property el 'on-scroll) (not (rect-empty? (element-bounds el))))
    (define rows (filter (lambda (r) (>= r (frozen el))) (shown-rows el)))
    (define columns (map car (shown-columns el)))
    (define range (and (pair? rows) (pair? columns) (grid-range (first rows) (first columns) (last rows) (last columns))))
    (unless (equal? range (grid-state-reported (state el)))
      (set-grid-state-reported! (state el) range)
      (run-callback! el 'on-scroll range))))
;; A leaf's layout; the size may be another, or the rows and columns.
(define (lay-out el c)
  (element-after-layout! el (lambda () (report-scroll! el)))
  (constraints-clamp c (intrinsic el)))

;; As little as shows the whole cell; one wider than the view shows its start.
(define (grid-view-scroll-to! el r c)
  ;; from start to start + extent, in a view of room at `at`: where the view goes, or #f
  (define (least at room start extent)
    (cond [(or (< start at) (> extent room)) (and (not (= start at)) start)]
          [(> (+ start extent) (+ at room)) (- (+ start extent) room)]
          [else #f]))
  (define i (- (min r (sub1 (nrows el))) (frozen el)))
  (when (>= i 0)
    (move-rows! el (lambda (top shift n height room) (settle-to-show i top shift n height room))))
  (define x (least (scroll-x el) (columns-room el) (columns-before el c) (col-w el c)))
  (when x (scroll-to-x! el x)))

;; The bars. A page is what fits less a little of what was in view: a row down the side, a column's width along the bottom.
;; Down the side it counts rows (rows-seen), so it needs the height of none but those in view.
(define (part-of n of) (if (zero? of) 0 (/ n of)))
(define (down-bar el)
  (define (track) (- (view-h el) (body-top el)))
  (scroll-bar 'vertical track
              (lambda ()
                (define-values (i shift) (if (bar-down? el) (place el) (values 0 0)))
                (define seen (and (bar-down? el) (rows-seen i (exact-round shift) (body-n el) (body-height el) (max 0 (track)))))
                (and seen (scroll-thumb (track) (cdr seen) (body-n el) (or (scroll-bar-dragged el 'vertical) (car seen)))))
              (lambda (f) (move-rows! el (lambda (_i _shift n height room) (settle-at (max 0 (min 1 f)) n height room))))
              (lambda (way)
                (define-values (i _shift) (place el))
                (scroll-rows! el (* way (max 1 (sub1 (page-rows el i way))))))))
(define (across-bar el)
  (define (track) (- (view-w el) (gutter-w el)))
  (define (page) (max (/ (columns-room el) 2) (- (columns-room el) (property el 'column-width))))
  (scroll-bar 'horizontal track
              (lambda ()
                (and (bar-across? el)
                     (scroll-thumb (track) (columns-room el) (columns-before el (ncols el))
                                   (or (scroll-bar-dragged el 'horizontal) (part-of (exact-round (scroll-x el)) (most-x el))))))
              (lambda (f) (scroll-to-x! el (* f (most-x el))))
              (lambda (way) (scroll-to-x! el (+ (scroll-x el) (* way (page)))))))
;; A press at x y on a bar: -> whether it was (the corner between the two bars is no one's, and taken).
(define (bar-press! el x y)
  (define on-down? (and (bar-down? el) (beside-view? el x)))
  (define on-across? (and (bar-across? el) (>= y (view-h el))))
  (cond [(and on-down? on-across?) #t]
        [on-down? (when (>= y (body-top el)) (scroll-bar-press! el (down-bar el) (- y (body-top el)))) #t]
        [on-across? (when (>= x (gutter-w el)) (scroll-bar-press! el (across-bar el) (- x (gutter-w el)))) #t]
        [else #f]))
