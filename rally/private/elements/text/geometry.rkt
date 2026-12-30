#lang racket/base
;; Where things are in a text view: the rows in view as a placement (placed-text.rkt), one below another as they are scrolled, or on the sheets of
;; paper in view (sheets.rkt). Whatever is asked of a place, by the pointer, the painter, a program or assistive technology, is asked of that placement.
(require racket/math "../../base/text-lib.rkt" "../../tree/element.rkt" "../../mechanisms/text-flow.rkt" "../../mechanisms/placed-text.rkt"
         "../../base/geom.rkt" "../../runtime/element-services.rkt" "../../mechanisms/text-view-state.rkt" (only-in "../../mechanisms/text-editing.rkt" view-composition document->shown shown->document) "state.rkt" "document.rkt" "column.rkt" "sheets.rkt")
(provide (all-from-out "column.rkt") text-column column-left-at placed placed-between placed-in-sight placed-in-band band placed-near position-at range-bounds ranges-bounds scrolled revealed max-scroll-x sideways?
         text-view-position-rect text-view-range-rects text-view-position-at)

;; (values x width): where the text's column starts, and how wide it is. On paper, all that the columns of the sheets take together, where they are now
(define (text-column el) (if (paper el) (sheets-column el) (text-room el)))

;; ---- the rows in view -------------------------------------------------------------------------------

;; Those that show, where the scroll puts them; and on to y, a place above or below the view.
(define (placed el #:to [y 0])
  (if (paper el) (placement (flow-of el) (rows-on-sheets el (min 0 y) (max (full-height el) (add1 y)))) (placed-by-scroll el (min 0 y) (max (full-height el) (add1 y)))))
(define (placed-between el from to)
  (if (paper el) (placement (flow-of el) (rows-on-sheets el from to)) (placed-by-scroll el from to)))
;; A view as high as its text, in something that scrolls, is mostly out of sight, and may have thousands of rows. Those in sight are painted and told to
;; assistive technology (rally #615), and some above and below them, so that not every step of the scrolling needs others.
(define (placed-in-sight el)
  (band-of el)
  (placed-in-band el))
;; The same by the band as it is, for the layout, before which nobody can say what will be in sight.
(define (placed-in-band el)
  (if (text-state-band (state el)) (let-values ([(from to) (band el)]) (placed-between el from to)) (placed el)))
;; -> from where to where that is
(define (band el)
  (define held (text-state-band (state el)))
  (if held (values (unzoomed el (car held)) (unzoomed el (cdr held))) (values 0 (full-height el))))
;; What of the view that is, (cons from to), or #f for all of it. It stays while all that is in sight is in it.
(define (band-of el)
  (define high (rect-h (element-bounds el)))
  (define-values (from to) (sight-of el))
  (define least 200)
  (define more (max least (/ (- to from) 2)))
  (define held (text-state-band (state el)))
  (define now
    (cond [(<= high (+ (- to from) (* 2 least))) #f]
          [(and held (in-band? held from to) (<= (- (cdr held) (car held)) (* 2 (+ (- to from) more more)))) held]
          [else (cons (max 0 (- from more)) (min high (+ to more)))]))
  (set-text-state-band! (state el) now)
  (element-watch-sight! el (and now (lambda ()
                                       (define-values (from to) (sight-of el))
                                       (unless (in-band? now from to)
                                         (band-of el)
                                         (invalidate! el '(measure paint accessibility))))))   ; the elements in the text are laid out by it
  now)
(define (in-band? band from to) (or (>= from to) (<= (car band) from to (cdr band))))
(define (sight-of el) (let ([s (element-sight el)]) (values (rect-y s) (+ (rect-y s) (rect-h s)))))
(define (placed-by-scroll el from to)
  (define-values (f drawn) (shown el))
  (define s (view el))
  (define-values (tx _w) (text-column el))
  (scroll-placement f (text-view-state-top s) (exact-round (max 0 (text-view-state-offset s))) (- tx (text-view-state-scroll-x (or drawn s))) pad
                    from to))
;; -> the rows to look for a point in, and the y to look at: beside or below what is on a page, the nearest place that is on it
(define (placed-near el x y) (if (paper el) (sheet-near el x y) (values (placed el #:to y) y)))
;; Where a position 0 across a row is, beside a point
(define (column-left-at el x y) (if (paper el) (let-values ([(left _w) (sheet-column el (sheet-beside el x y))]) left) (text-left el)))
;; -> the position nearest a point, and its affinity
(define (position-at el x y) (let-values ([(p at) (placed-near el x y)]) (placement-position-at p x at)))
;; Where [from, to) of the text laid out is drawn, a rectangle for each piece of a row in view; for from = to, the caret's place.
(define (range-bounds el from to) ((ranges-bounds el) from to))
;; The same as a procedure of from and to, of the rows as they stand now
(define (ranges-bounds el) (placement-ranges (placed el)))

;; ---- where a position is on screen (#351) -------------------------------------------------------------

;; These are in the element's own places.
;; The flow that is drawn has an input method's composition in place of the selection, so what follows it has moved (text-editing.rkt).
(define (composition el) (view-composition (view el)))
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
     (define at (document->shown (composition el) pos))
     (cond
       [(or (> at (rope-length (text-flow-text f))) (inside-unit? f at)) #f]
       [else (define r (placement-caret (placed el) at affinity)) (and r (zoomed-rect el r))])]))
(define (text-view-range-rects el from to)
  (text-view-document el)
  (define n (editor-state-length (text-view-document el)))
  (define a (min from to n)) (define b (min (max from to) n))
  (if (and (laid-out? el) (< a b)) (map (lambda (r) (zoomed-rect el r)) (range-bounds el (document->shown (composition el) a) (document->shown (composition el) b))) '()))
(define (text-view-position-at el x y)
  (text-view-document el)
  (and (laid-out? el)
       (let-values ([(p _side) (position-at el (unzoomed el x) (unzoomed el y))])
         (min (shown->document (composition el) p) (editor-state-length (text-view-document el))))))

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
