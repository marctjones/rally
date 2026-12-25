#lang racket/base
;; Where things are in a text view: the rows in view as a placement (placed-text.rkt), one below another as they are scrolled, or on the sheets of
;; paper in view (sheets.rkt). Whatever is asked of a place, by the pointer, the painter, a program or assistive technology, is asked of that placement.
(require racket/math "../../base/text-lib.rkt" "../../tree/element.rkt" "../../mechanisms/text-flow.rkt" "../../mechanisms/placed-text.rkt"
         "../../mechanisms/text-view-state.rkt" "state.rkt" "document.rkt" "column.rkt" "sheets.rkt")
(provide (all-from-out "column.rkt") placed placed-near position-at range-bounds scrolled revealed max-scroll-x sideways?
         text-view-position-rect text-view-range-rects text-view-position-at)

;; ---- the rows in view -------------------------------------------------------------------------------

;; Those that show, where the scroll puts them; and on to y, a place above or below the view.
(define (placed el #:to [y 0])
  (if (paper el) (placement (flow-of el) (rows-on-sheets el (min 0 y) (max (full-height el) (add1 y)))) (placed-by-scroll el y)))
(define (placed-by-scroll el y)
  (define-values (f drawn) (shown el))
  (define s (view el))
  (define-values (tx _w) (text-column el))
  (scroll-placement f (text-view-state-top s) (exact-round (max 0 (text-view-state-offset s))) (- tx (text-view-state-scroll-x (or drawn s))) pad
                    (min 0 y) (max (full-height el) (add1 y))))
;; -> the rows to look for a point at y in, and the y to look at: beside or below what is on a page, the nearest place that is on it
(define (placed-near el y) (if (paper el) (sheet-near el y) (values (placed el #:to y) y)))
;; -> the position nearest a point, and its affinity
(define (position-at el x y) (let-values ([(p at) (placed-near el y)]) (placement-position-at p x at)))
;; Where [from, to) of the text laid out is drawn, a rectangle for each piece of a row in view; for from = to, the caret's place.
(define (range-bounds el from to) (placement-range-rects (placed el) from to))

;; ---- where a position is on screen (#351) -------------------------------------------------------------

;; The flow that is drawn has an input method's composition in place of the selection, so what follows it has moved.
;; A position of the document, as that flow counts; and back, where all of the composition is the selection's start.
(define (document->shown el pos)
  (define s (view el)) (define p (text-view-state-preedit s))
  (define from (view-selection-from s)) (define to (view-selection-to s))
  (cond [(or (not p) (<= pos from)) pos]
        [(< pos to) from]
        [else (+ pos (- (string-length (preedit-text p)) (- to from)))]))
(define (shown->document el pos)
  (define s (view el)) (define p (text-view-state-preedit s))
  (define from (view-selection-from s)) (define to (view-selection-to s))
  (define n (if p (string-length (preedit-text p)) 0))
  (cond [(or (not p) (<= pos from)) pos]
        [(< pos (+ from n)) from]
        [else (+ (- pos n) (- to from))]))
;; Whether pos is inside what a fold hides or something else is shown for, where no caret can stand.
(define (inside-unit? f pos)
  (define u (flow-hidden-range f pos pos))
  (and u (< (car u) pos (cdr u))))
(define (text-view-position-rect el pos [affinity 'after])
  (text-view-document el)
  (cond
    [(not (laid-out? el)) #f]
    [else
     (define f (flow-of el))
     (define at (document->shown el pos))
     (cond
       [(or (> at (rope-length (text-flow-text f))) (inside-unit? f at)) #f]
       [else (placement-caret (placed el) at affinity)])]))
(define (text-view-range-rects el from to)
  (text-view-document el)
  (define n (editor-state-length (text-view-document el)))
  (define a (min from to n)) (define b (min (max from to) n))
  (if (and (laid-out? el) (< a b)) (range-bounds el (document->shown el a) (document->shown el b)) '()))
(define (text-view-position-at el x y)
  (text-view-document el)
  (and (laid-out? el)
       (let-values ([(p _side) (position-at el x y)])
         (min (shown->document el p) (editor-state-length (text-view-document el))))))

;; ---- scrolling ------------------------------------------------------------------------------------------

;; s with the text moved up by dy, as far as there is text.
(define (scrolled el s dy)
  (if (paper el) (state-at-desk el s (+ (desk-top el s) dy)) (view-scroll s (flow-of el) dy (view-height el))))
;; s scrolled as little as shows its caret, in the flow that is drawn.
(define (revealed el s)
  (define-values (_x w) (text-column el))
  (if (paper el) (revealed-on-sheet el s) (view-reveal s (flow-of el) (view-height el) (and (not (wraps? el)) w))))
;; How far the view can be scrolled sideways: a sheet to its other side; a text that does not wrap to the end of the widest row in view, or as far as
;; it is.
(define (max-scroll-x el)
  (define-values (_x w) (text-column el))
  (cond [(paper el) (sheet-overflow el)]
        [(wraps? el) 0]
        [else (for/fold ([most (text-view-state-scroll-x (view el))]) ([r (in-list (placement-rows (placed el)))])
                (max most (- (flow-row-right (placed-row-row r)) w)))]))
(define (sideways? el) (or (not (wraps? el)) (and (paper el) (> (sheet-overflow el) 0))))
