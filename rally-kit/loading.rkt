#lang racket/base
;; Loading outlines (#362): the shape of what is to come, while it is being fetched. For task-view's #:pending.
;;
;;   (task-view folder read-letters #:pending (lambda () (loading-rows 5)) #:done letters-list #:failed say-why)
;;
;;   (loading-lines 3)   lines of text, the last one shorter
;;   (loading-rows 5)    rows of a list: a circle, and two lines beside it
;;   (loading-shape #:width 120 #:height 80)   one shape, to make other outlines of
;;
;; A light goes over the shapes, at the pace of a progress bar that does not know how far it is; where nothing may move
;; they are still. A screen reader hears one thing, that it is loading, and nothing of the shapes.
(require racket/contract/base "../rally/main.rkt" "../rally/draw.rkt" "../rally/element.rkt" "words.rkt")
(provide loading-shape loading-lines loading-rows)

(define reach 0.35)   ; how far the light spreads to each side, in widths of the shape

;; base, with the light's middle at `at`: 0 is the shape's left edge and 1 its right one
(define (lit base light at)
  (define (color x) (interpolate light base (min 1 (/ (abs (- x at)) reach))))
  (linear-gradient #:from 'left
                   (for/list ([x (in-list (list 0 (- at reach) at (+ at reach) 1))] #:when (<= 0 x 1)) (cons x (color x)))))

(define ((draw-shape radius) el g w h)
  (define t (element-theme el))
  (define base (theme-color t 'stroke))
  ;; the pace is that of the style 'progress, which the shape has
  (define phase (motion-phase el 'busy #:part 'fill))
  (fill-rounded-rect! g
                      (if phase
                          (lit base (interpolate base (theme-color t 'surface) 0.7) (- (* phase (+ 1 (* 2 reach))) reach))
                          base)
                      0 0 w h (min radius (/ w 2) (/ h 2))))

(define-control loading-shape stack-type #:without '(orientation gap padding align backdrop style)
  (properties [radius 4 #:contract (>=/c 0)])
  (lambda (opts pass)
    (pass column #:style 'progress #:height 12 #:backdrop (draw-shape (hash-ref opts '#:radius)))))

;; An outline is one node for a screen reader, which is told when it comes.
(define ((outline who make) opts pass n)
  (unless (exact-positive-integer? n) (raise-argument-error who "exact-positive-integer?" n))
  (pass column #:role 'progress #:live 'polite #:name (or (hash-ref opts '#:name) (kit-word 'loading))
        #:gap (hash-ref opts '#:gap) (make n)))

(define (lines n)
  (for/list ([i (in-range n)])
    (if (and (> n 1) (= i (sub1 n)))
        (row (loading-shape #:grow 3) (column #:grow 2))
        (loading-shape))))

(define (rows n)
  (for/list ([_ (in-range n)])
    (row #:gap 10 #:align 'center
         (loading-shape #:width 32 #:height 32 #:radius 16)
         (column #:grow 1 #:gap 6 (lines 2)))))

(define-control loading-lines stack-type #:without '(orientation role live)
  (properties [name #f #:contract (or/c #f string?)] [gap 8 #:contract (>=/c 0)])
  (outline 'loading-lines lines))
(define-control loading-rows stack-type #:without '(orientation role live)
  (properties [name #f #:contract (or/c #f string?)] [gap 12 #:contract (>=/c 0)])
  (outline 'loading-rows rows))
