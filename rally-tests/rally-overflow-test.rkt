#lang racket/base
;; An element that shows part of its content draws nothing outside its bounds (#199): damage is reckoned from the
;; bounds, so what is drawn past them stays on the screen when the element has scrolled or gone.
(require rackunit "pixels.rkt" racket/string
         "../rally/private/base/geom.rkt" "../rally/private/drawing/gfx.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/tree/element.rkt" "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt"
         "../rally/private/mechanisms/item-source.rkt" "../rally/private/mechanisms/grid-source.rkt" "../rally/private/elements/list-view.rkt" "../rally/private/elements/grid-view.rkt"
         "../rally/private/elements/text.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/elements/text-view.rkt" "../rally/private/elements/scroll-area.rkt"
         "../rally/private/controls/tree.rkt" "../rally/private/controls/tabs.rkt" "../rally/private/controls/data-grid.rkt")

(define W 420) (define H 300)
(define (picture hl)
  (define bm (headless-picture hl))
  (define w (image-width bm)) (define h (image-height bm))
  (define bs (make-bytes (* 4 w h)))
  (get-argb-pixels bm 0 0 w h bs)
  (values bs w h))
;; el at 40, 40 in a window; the window's pixels outside el that are not the window's ground, as a count
(define (ink-outside el)
  (define hl (make-headless (column #:padding 40 #:align 'start el) #:width W #:height H #:theme light-theme))
  (headless-paint-all! hl)
  (define-values (bs w h) (picture hl))
  (define scale (/ w W))
  (define b (element-absolute-bounds el))
  (define-values (left top) (values (* scale (rect-x b)) (* scale (rect-y b))))
  (define-values (right bottom) (values (+ left (* scale (rect-w b))) (+ top (* scale (rect-h b)))))
  (for*/sum ([y (in-range h)] [x (in-range w)] #:unless (and (<= left x (sub1 right)) (<= top y (sub1 bottom))))
    (define at (* 4 (+ x (* y w))))
    (if (equal? (subbytes bs at (+ at 4)) (subbytes bs 0 4)) 0 1)))

(define words (string-join (for/list ([i (in-range 60)]) (format "word~a" i)) " "))
(define many (list-source (build-list 50 values) #:label (lambda (i) (format "Row ~a: the quick brown fox jumps over it" i))))
(define (cells [columns 20]) (grid-source #:rows (lambda () 50) #:columns (lambda () columns) #:cell (lambda (r c) (format "cell ~a ~a" r c))))
(define kinds
  (list
   (cons "list-view" (lambda (d) (list-view #:source many #:selected 5 #:width 130 #:height 130 #:direction d)))
   (cons "list-view with columns" (lambda (d) (list-view #:source many #:columns '(("Name" #f) ("Size" 60)) #:width 130 #:height 130 #:direction d)))
   (cons "menu" (lambda (d) (list-view #:source many #:role 'menu #:width 130 #:height 130 #:direction d)))
   (cons "tree" (lambda (d) (tree '(1 2 3 4 5 6 7 8 9) (lambda (v) '()) #:width 130 #:height 130 #:direction d)))
   (cons "tab strip" (lambda (d) (list-view #:source many #:role 'tab-list #:width 130 #:direction d)))
   (cons "grid-view" (lambda (d) (grid-view #:source (cells) #:selection (cell-selection 4 0) #:width 130 #:height 130 #:direction d)))
   (cons "grid-view with room across" (lambda (d) (grid-view #:source (cells 1) #:width 200 #:height 130 #:direction d)))
   (cons "data-grid" (lambda (d) (data-grid #:source (cells) #:width 130 #:height 130 #:direction d)))
   (cons "text-field" (lambda (d) (text-field words #:width 130 #:direction d)))
   (cons "text-view" (lambda (d) (text-view (text-document words) #:width 130 #:height 133 #:direction d)))
   (cons "scroll-area" (lambda (d) (scroll-area (text words) #:width 130 #:height 33 #:direction d)))))

(for* ([k (in-list kinds)] [d (in-list '(ltr rtl))])
  (test-case (format "~a, ~a: nothing is drawn outside it" (car k) d)
    (check-equal? (ink-outside ((cdr k) d)) 0)))

(test-case "what a list or a grid showed of its last row goes with it"
  (for ([make (in-list (list (lambda () (list-view #:source many #:width 130 #:height 130))
                             (lambda () (grid-view #:source (cells 1) #:width 200 #:height 130))))])
    (define top (column #:padding 40 #:align 'start (make)))
    (define hl (make-headless top #:width W #:height H #:theme light-theme))
    (headless-frame! hl)
    (set-children! top '())
    (headless-frame! hl)
    (define-values (bs w h) (picture hl))
    (check-true (for/and ([at (in-range 0 (bytes-length bs) 4)]) (equal? (subbytes bs at (+ at 4)) (subbytes bs 0 4))))))
