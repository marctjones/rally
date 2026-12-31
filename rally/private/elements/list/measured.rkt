#lang racket/base
;; The kinds that show every row: a menu, a tab strip and a list box. Where each row is, and the size they all come to.
(require racket/math "../../base/geom.rkt" "../../mechanisms/item-source.rkt" (only-in "../../drawing/look.rkt" text-size) "../../paint-kit/base.rkt" (only-in "../../runtime/element-services.rkt" element-theme)
         "state.rkt" "kind.rkt" "rows.rkt")
(provide extents icon-column? intrinsic)

(define (extents el)
  (and (measured? el)
       (let ([rs (list-view-rows el)] [st (state el)])      ; the rows first, since those that caught up with their data have no extents
         (define made (list (element-look el) (element-look el 'selected) (element-theme el)))   ; as usual-height (kind.rkt), another text size measures again
         (define known (list-state-extents st))
         (unless (and known (andmap eq? (car known) made)) (set-list-state-extents! st (cons made (measure-rows el rs))))
         (cdr (list-state-extents st)))))
(define (measure-rows el rs)
  (define font (look-ref (element-look el) 'font))
  ;; a tab has room for its label in the font of the selected one too, so that choosing one moves no other
  (define chosen (look-ref (element-look el 'selected) 'font font))
  (define (label-w s) (let-values ([(w h) (text-size s font)] [(cw ch) (text-size s chosen)]) (max w cw)))
  (define h? (horizontal? el))
  (for/fold ([at (if h? (list-pad-of el) (rows-top el))] [acc '()] #:result (list->vector (reverse acc)))
            ([i (in-range (rows-count rs))])
    (define it (source-row-item (rows-ref rs i)))
    (define e
      (cond [(source-separator? (src el) it) sep-h]
            [h? (+ (* 2 tab-pad) (exact-ceiling (label-w (source-label (src el) it))) (if (source-icon (src el) it) (+ (icon-size-of el) gap) 0))]
            [else (row-h el)]))
    (values (+ at e) (cons (cons at e) acc))))

;; Whether rows from to end have a column of icons before their labels: one has an icon, or a check mark's place (a
;; checked menu item shows the mark there, an unchecked one keeps the room). Every one of them is then set in by it,
;; which the list's own width reckons with too.
(define (icon-column? el from end)
  (define rs (list-view-rows el)) (define s (src el))
  (for/or ([i (in-range from end)])
    (define it (source-row-item (rows-ref rs i)))
    (and (or (source-icon s it) (source-checked s it)) #t)))

(define (intrinsic el)
  (define ex (extents el))
  (cond
    [(horizontal? el)
     (define pad (list-pad-of el))
     (size (+ (* 2 pad) (if (zero? (vector-length ex)) 0 (let ([e (vector-ref ex (sub1 (vector-length ex)))]) (+ (car e) (cdr e)))))
           (+ (row-h el) (* 2 pad)))]
    [ex
     (define font (look-ref (element-look el) 'font))
     (define s (src el)) (define rs (list-view-rows el))
     ;; the widest label beside the widest detail, so that nothing is cut and the details of all rows have one column
     (define-values (label detail)
       (for/fold ([label 0] [detail 0]) ([i (in-range (rows-count rs))])
         (define it (source-row-item (rows-ref rs i)))
         (define d (source-detail s it))
         (values (max label (text-width (source-label s it) font)) (if d (max detail (+ (text-width d font) detail-gap)) detail))))
     (define widest (+ label detail))
     (define icons (if (icon-column? el 0 (rows-count rs)) (+ (icon-size-of el) gap) 0))
     (size (max 120 (exact-ceiling (+ widest icons (* 2 (inset-of el)))))
           (+ (list-pad-of el)
              (if (zero? (vector-length ex)) 0 (let ([e (vector-ref ex (sub1 (vector-length ex)))]) (+ (car e) (cdr e))))
              (list-pad-of el)))]
    [(tiled? el) (let ([tile (tile-size-of el)]) (size (+ (* 4 (car tile)) (* 2 (inset-of el))) (+ (* 3 (cdr tile)) (* 2 (list-pad-of el)))))]
    [else (size 200 (+ (* 8 (row-h el)) (* 2 (list-pad-of el))))]))
