#lang racket/base
;; The headers and footers of a text view's pages in view (rally #436), and what stands at their feet (#520): what the page-setup says for each, laid out (edge-lines.rkt) and
;; set in the middle of its margin, or as far from the paper's edge as it says, or at the bottom of the text's room. They are shown and told to assistive technology, and no
;; part of the text. One that is a margin-text is edited there (margin.rkt).
(require racket/list racket/string "../../base/geom.rkt" "../../base/text-lib.rkt" "../../mechanisms/text-flow.rkt" "../../mechanisms/placed-text.rkt"
         "../../mechanisms/page-layout.rkt" "../../mechanisms/page-foot.rkt" "../../tree/element.rkt" "state.rkt" "column.rkt" "edge-lines.rkt" "sheets.rkt")
(provide pages-said (struct-out edge) edges-in-view edges-of-sheet margin-said)

;; The number of pages, for a person to read. While they are being worked out after an edit it is what it was, so that it does not flicker.
(define (pages-said el)
  (define p (pages-of el (flow-of el)))
  (define st (state el))
  (when (or (paged-known? p) (not (text-state-counted st))) (set-text-state-counted! st (paged-count p)))
  (text-state-counted st))
;; What the setup says for the header or the footer of page n, from 0, one that is known
(define (margin-said el side n)
  (define info (paged-info (pages-of el (flow-of el)) n))
  (define on (page-info-setup info))
  (define say (if (eq? side 'header) (page-setup-header on) (page-setup-footer on)))
  (and say (page-says say (page-info-number info) (max (page-info-sheet info) (pages-said el)) info)))

;; side: 'header, 'footer or 'foot. part: 'whole, or 'left, 'middle or 'right of a page-line; at the foot (list name) of the text, or 'separator. page: which of all, from 1.
;; bounds: the margin it is in, a page-line's as wide as they are, and at the foot where it stands. text: what it says. said: the margin-text that it is, or #f. from: how far
;; below the top of that its first row here is, for one at the foot that goes on from a page before
(struct edge (side part page placement bounds text said from))
(define (edges-in-view el)
  (append-map (lambda (sheet) (edges-of-sheet el (car sheet) (cdr sheet))) (sheets-in-view el)))
;; Those of sheet n, which is y below the view's top
(define (edges-of-sheet el n y)
  (define p (pages-of el (flow-of el)))
  (define info (paged-info p n))
  (define on (page-info-setup info))
  (define-values (tx tw) (sheet-column el on))
  (define page (add1 n))
  (define (px distance) (and distance (* (page-setup-scale on) distance)))
  (define top (paged-top p n))
  (define end (+ top (paged-room p n)))
  ;; y, high: of the margin, as it is on this page. distance: from the paper's edge, or #f
  (define (made side say y high distance)
    (define v (and say (> high 0) (margin-said el side n)))
    (define parts (edge-parts el v tw on))
    ;; one below another they stand in the middle of the margin, their first lines on one line
    (define lowest (parts-baseline parts))
    (define room (parts-height parts))
    (define from
      (cond [(not distance) (+ y (max 0 (floor (/ (- high room) 2))))]
            [(eq? side 'header) (+ y distance)]
            [else (max y (- (+ y high) distance room))]))
    (for/list ([p (in-list parts)])
      (define placed (one-below-another (part-rows p) (for/list ([x (in-list (part-places p))]) (+ tx x)) (+ from (- lowest (part-baseline p))) y (+ y high)))
      (edge side (part-name p) page (placement (part-flow p) placed) (if (eq? (part-name p) 'whole) (rect tx y tw high) (rect (+ tx (part-from p)) y (max 0 (- (part-to p) (part-from p))) high))
            (string-trim (rope->string (text-flow-text (part-flow p)))) (and (margin-text? v) v) 0)))
  (append (made 'header (page-setup-header on) y top (px (page-setup-header-distance on)))
          (feet el p n tx tw (+ y end) on)
          (made 'footer (page-setup-footer on) (+ y end) (- (sheet-height on) end) (px (page-setup-footer-distance on)))))
;; What is at the foot of the page that ends at `end`
(define (feet el p n tx tw end on)
  (define-values (pieces high goes-on?) (paged-foot p n))
  (define (at-foot part v rows y said from)
    (define f (foot-flow el v tw on))
    (define h (for/sum ([r (in-list rows)]) (flow-row-height r)))
    (edge 'foot part (add1 n) (placement f (one-below-another rows (map (lambda (_r) tx) rows) y y (+ y h))) (rect tx y tw h)
          (string-trim (rope-ref-string (text-flow-text f) (flow-row-start (car rows)) (flow-row-end (last rows)))) said from))
  (define foot (page-setup-foot (paper el))) (define separator (page-setup-foot-separator (paper el)))
  (define line (and separator (pair? pieces) (separator goes-on?)))
  (define first-one (if line (list (at-foot 'separator line (foot-rows el line tw on) (- end high) #f 0)) '()))
  (for/fold ([out first-one] [y (if line (rect-bottom (edge-bounds (car first-one))) (- end high))] #:result (reverse out)) ([q (in-list pieces)])
    (define v (foot (foot-piece-name q)))
    (define rows (if v (foot-rows el v tw on) '()))
    (cond
      [(> (min (length rows) (foot-piece-to q)) (foot-piece-from q))
       (define-values (before here) (split-at rows (foot-piece-from q)))
       (define e (at-foot (list (foot-piece-name q)) v (take here (- (min (length rows) (foot-piece-to q)) (foot-piece-from q))) y (and (margin-text? v) v)
                          (for/sum ([r (in-list before)]) (flow-row-height r))))
       (values (cons e out) (rect-bottom (edge-bounds e)))]
      [else (values out y)])))
;; Rows with their left ends at xs, the first with its top at y, that show between top and bottom
(define (one-below-another rows xs y top bottom)
  (for/fold ([placed '()] [at y] #:result (reverse placed)) ([r (in-list rows)] [x (in-list xs)])
    (values (cons (placed-row r x at top bottom) placed) (+ at (flow-row-height r)))))
