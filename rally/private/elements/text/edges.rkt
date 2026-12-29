#lang racket/base
;; The headers and footers of a text view's pages in view (rally #436): what the page-setup says for each, laid out (edge-lines.rkt) and set in the middle of
;; its margin, or as far from the paper's edge as it says. They are shown and told to assistive technology, and no part of the text.
(require racket/list racket/string "../../base/geom.rkt" "../../base/text-lib.rkt" "../../mechanisms/text-flow.rkt" "../../mechanisms/placed-text.rkt"
         "../../mechanisms/page-layout.rkt" "state.rkt" "column.rkt" "edge-lines.rkt" "sheets.rkt")
(provide pages-said (struct-out edge) edges-in-view)

;; The number of pages, for a person to read. While they are being worked out after an edit it is what it was, so that it does not flicker.
(define (pages-said el)
  (define p (pages-of el (flow-of el)))
  (define st (state el))
  (when (or (paged-known? p) (not (text-state-counted st))) (set-text-state-counted! st (paged-count p)))
  (text-state-counted st))

;; side: 'header or 'footer. part: 'whole, or 'left, 'middle or 'right of a page-line. page: which of all, from 1. bounds: the margin it is in, a page-line's as wide as they
;; are. text: what it says
(struct edge (side part page placement bounds text))
(define (edges-in-view el)
  (define p (pages-of el (flow-of el)))
  (define sheets (sheets-in-view el))
  (define any? (for/or ([sheet (in-list sheets)]) (define on (paged-page-setup p (car sheet))) (or (page-setup-header on) (page-setup-footer on))))
  (define count (and any? (pages-said el)))
  ;; y, high: of the margin, as it is on this page. distance: from the paper's edge, or #f
  (define (made side say info on y high distance)
    (define-values (tx tw) (sheet-column el on))
    (define page (page-info-sheet info))
    (define parts (if (and say (> high 0)) (edge-parts el (page-says say (page-info-number info) (max page count) info) tw) '()))
    ;; one below another they stand in the middle of the margin, their first lines on one line
    (define lowest (parts-baseline parts))
    (define room (parts-height parts))
    (define from
      (cond [(not distance) (+ y (max 0 (floor (/ (- high room) 2))))]
            [(eq? side 'header) (+ y distance)]
            [else (max y (- (+ y high) distance room))]))
    (for/list ([p (in-list parts)])
      (define-values (placed _end)
        (for/fold ([placed '()] [at (+ from (- lowest (part-baseline p)))] #:result (values (reverse placed) at)) ([r (in-list (part-rows p))] [x (in-list (part-places p))])
          (values (cons (placed-row r (+ tx x) at y (+ y high)) placed) (+ at (flow-row-height r)))))
      (edge side (part-name p) page (placement (part-flow p) placed) (if (eq? (part-name p) 'whole) (rect tx y tw high) (rect (+ tx (part-from p)) y (max 0 (- (part-to p) (part-from p))) high))
            (string-trim (rope->string (text-flow-text (part-flow p)))))))
  (append* (for/list ([sheet (in-list (if any? sheets '()))])
             (define-values (n y) (values (car sheet) (cdr sheet)))
             (define info (paged-info p n))
             (define on (page-info-setup info))
             (define (px distance) (and distance (* (page-setup-scale on) distance)))
             (define top (paged-top p n))
             (define end (+ top (paged-room p n)))
             (append (made 'header (page-setup-header on) info on y top (px (page-setup-header-distance on)))
                     (made 'footer (page-setup-footer on) info on (+ y end) (- (sheet-height on) end) (px (page-setup-footer-distance on)))))))
