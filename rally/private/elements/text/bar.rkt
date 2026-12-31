#lang racket/base
;; The text view's scroll bar, and the measuring of what was not laid out yet, which it speaks of (rally #467).
(require racket/list "../../base/geom.rkt" "../../base/text-lib.rkt" "../../tree/element.rkt" "../../drawing/look.rkt" "../../drawing/gfx.rkt" "../../runtime/element-services.rkt"
         "../../mechanisms/text-flow.rkt" "../../mechanisms/flow-heights.rkt" "../../mechanisms/placed-text.rkt" "../../mechanisms/page-layout.rkt" "../../mechanisms/text-view-state.rkt"
         "../../paint-kit/base.rkt" "../../paint-kit/scroll-bar.rkt" "state.rkt" "document.rkt" "geometry.rkt" "sheets.rkt" "edges.rkt")
(provide bar-track more-text? scroll-to-fraction on-bar? bar-place paint-bar measure-later! how-far-down)

;; What was not laid out yet is measured a little at a time once nothing has changed for a while, so that the scroll bar comes to say
;; what is so. Not in a text so long that this takes a computer many seconds: its bar goes on by what was measured, and a guess for the rest.
(define measure-delay 300)     ; ms after the last layout
(define measure-pause 12)      ; between two slices, for what the person does meanwhile
(define measure-slice 4)
(define measured-most 1000000) ; characters
(define (measure-later! el [wait measure-delay] [from (current-inexact-milliseconds)])
  ;; a view that was taken out of its window, and hears a blur, has no room to be measured in; laid out again, it asks again (rally #715)
  (unless (or (not (element-root-of el)) (text-state-drag (state el)) (scroll-bar-held? el))   ; the last two have the element's one call to come; let-go! asks again
    (if (left-to-measure? el)
        (element-wake! el wait (lambda (now) (measure-some! el now)) #:from from)
        (element-wake! el 0 #f))))
;; Pages are worked out however long the text is, since a person asks how many there are.
(define (left-to-measure? el)
  (define f (flow-of el))
  (if (paper el)
      (let ([p (pages-of el f)]) (or (not (paged-known? p)) (not (eqv? (paged-count p) (text-state-told-pages (state el))))))
      (and (<= (rope-length (text-flow-text f)) measured-most) (or (text-state-band (state el)) (bar-shown? el (placed el))) (not (heights-known? (heights-of el f))))))
(define (measure-some! el now)
  (define before (bar-place el))
  (define said (and (paper el) (pages-said el)))
  (define end (+ (current-inexact-milliseconds) measure-slice))
  (define (enough?) (>= (current-inexact-milliseconds) end))
  (define f (flow-of el))
  (if (paper el) (paged-measure! (pages-of el f) (flow-afresh f) enough?) (heights-measure! (heights-of el f) enough?))
  (unless (and (equal? before (bar-place el)) (or (not (paper el)) (equal? said (pages-said el)))) (invalidate! el '(paint accessibility)))
  (when (paper el)
    (define p (pages-of el f))
    (when (and (paged-known? p) (not (eqv? (paged-count p) (text-state-told-pages (state el)))))
      (set-text-state-told-pages! (state el) (paged-count p))
      (run-callback! el 'on-pages (paged-count p))))
  (measure-later! el measure-pause now))
;; Whether the text goes on below a view of which only what is in sight is laid out (geometry.rkt): by its height, and while that is being worked out, as
;; it was. Of a text that is too long to be measured all rows are laid out.
(define (more-below? el)
  (define s (view el))
  (define f (flow-of el))
  (define hs (heights-of el f))
  (define (ends-below? y) (> y (add1 (full-height el))))
  (cond
    [(> (rope-length (text-flow-text f)) measured-most)
     (define r (last (placement-rows (placed el))))
     (or (and (flow-row-after f (placed-row-row r)) #t) (ends-below? (+ (placed-row-y r) (flow-row-height (placed-row-row r)))))]
    [(heights-known? hs)
     (define below? (ends-below? (+ pad (- (heights-total hs) (heights-row-top hs (flow-top-row f (text-view-state-top s))) (text-view-state-offset s)))))
     (set-text-state-more-below?! (state el) below?)
     below?]
    [else (text-state-more-below? (state el))]))
;; Whether some of the text is above what the view shows, and whether some is below it. p: the rows in view.
(define (above-and-below el p)
  (define s (view el))
  (define rows (placement-rows p))
  (if (paper el)
      (let ([Y (desk-top el)]) (values (> Y 1/2) (> (- (desk-height el (pages-of el (flow-of el))) (+ Y (full-height el))) 1/2)))
  (values (or (> (text-view-state-top s) 0) (> (text-view-state-offset s) 0))
          (if (text-state-band (state el))
              (more-below? el)
              (and (pair? rows)
               (let* ([r (last rows)] [row (placed-row-row r)])
                 (or (flow-row-after (placement-flow p) row) (> (+ (placed-row-y r) (flow-row-height row)) (add1 (full-height el)))))
               #t)))))
(define (more-text? el [p (placed-in-band el)]) (let-values ([(above? below?) (above-and-below el p)]) (or above? below?)))
;; Whether there is a bar: not when all of the text is in view, and not on paper.
(define (bar-shown? el p) (and (not (printed? el)) (> (bar-track el) 30) (more-text? el p)))
;; The bar is as large at every zoom of the sheets: its places are the element's own.
(define (bar-track el) (* (sheet-zoom el) (full-height el)))
;; The thumb's top and height, or #f when there is no bar. In half pixels, so that not every row that is measured moves it.
(define (bar-place el [p (placed-in-band el)])
  (cond
    [(bar-shown? el p)
     (define f (placement-flow p))
     (define-values (above? below?) (above-and-below el p))
     (define hs (heights-of el f))
     (unless (paper el) (for ([r (in-list (placement-rows p))]) (heights-note! hs (placed-row-row r))))
     (define visible (view-height el))
     (define total (max visible (if (paper el) (desk-height el (pages-of el f)) (heights-total hs))))
     (define s (view el))
     (define fraction
       (cond [(scroll-bar-dragged el)]   ; while it is dragged, where the pointer has it
             [(not below?) 1]
             [(not above?) 0]
             [(paper el) (/ (desk-top el) (max 1 (- total visible)))]
             [else (/ (+ (heights-row-top hs (flow-top-row f (text-view-state-top s))) (text-view-state-offset s)) (max 1 (- total visible)))]))
     (define thumb (scroll-thumb (bar-track el) visible total fraction))
     (define (halves x) (/ (round (* 2 x)) 2))
     (cons (halves (car thumb)) (halves (cdr thumb)))]
    [else #f]))
;; (values y most): how far the text is scrolled, and how far it can be.
(define (how-far-down el)
  (define p (placed-in-band el))
  (cond
    [(not (more-text? el p)) (values 0 0)]
    [else
     (define f (placement-flow p))
     (define s (view el))
     (define hs (heights-of el f))
     (define most (max 0 (- (if (paper el) (desk-height el (pages-of el f)) (heights-total hs)) (view-height el))))
     (define-values (above? below?) (above-and-below el p))
     (values (cond [(not below?) most] [(not above?) 0] [(paper el) (min most (desk-top el))]
                   [else (min most (+ (heights-row-top hs (flow-top-row f (text-view-state-top s))) (text-view-state-offset s)))])
             most)]))
;; The state scrolled to a fraction of the way from the text's start to its end.
(define (scroll-to-fraction el fraction)
  (define f (flow-of el))
  (define h (view-height el))
  (cond
    [(paper el)
     (define p (pages-of el f))
     (when (>= fraction 1) (paged-measure! p (flow-afresh f) (lambda () #f)))
     (state-at-desk el (text-view-state-of el) (* fraction (max 0 (- (desk-height el p) h))))]
    [else
     (define hs (heights-of el f))
     ;; a jump to a fraction is of the height of all the text, so what was guessed is measured first
     (unless (heights-known? hs) (heights-measure! hs (lambda () #f)))
     (define-values (r off)
       (if (>= fraction 1)
           (values (flow-row-at f (rope-length (text-flow-text f))) 0)
           (heights-row-at hs (* fraction (max 0 (- (heights-total hs) h))))))
     (view-scroll-to-row (text-view-state-of el) f r off h)]))
;; Whether a press at x is on the bar.
(define (on-bar? el x)
  (and (if (bar-left? el) (< x scroll-bar-reach) (>= x (- (* (sheet-zoom el) (view-width el)) scroll-bar-reach))) (bar-place el) #t))
(define (paint-bar el g p w)
  (define place (bar-place el p))
  (when place
    (draw-scroll-thumb! g el (if (bar-left? el) 2 (- w bar-width -2)) (+ (car place) scroll-thumb-inset) 4 (- (cdr place) (* 2 scroll-thumb-inset))
                        (look-ref (element-look el) 'foreground))
    (paint-scroll-marks el g w)))
;; Marks on the bar for #:scroll-marks, by the line of each position.
(define (paint-scroll-marks el g w)
  (define marks (property el 'scroll-marks))
  (when (pair? marks)
    (define t (editor-state-text (text-view-document el)))
    (define n (max 1 (rope-line-count t)))
    (define h (bar-track el))
    (define ink (look-ref (element-look el 'selection) 'background (look-ref (element-look el) 'foreground)))
    (define x (if (bar-left? el) 1 (- w bar-width -1)))
    (when ink
      (for ([pos (in-list marks)])
        (define y (* h (/ (sub1 (rope-offset->line t (min pos (editor-state-length (text-view-document el))))) n)))
        (fill-rect! g ink x y 4 2)))))
