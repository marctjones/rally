#lang racket/base
;; The headers and footers of a text view's pages (rally #436): what the page-setup says for each page in view, laid out in a flow of its own as
;; wide as the text and set in the middle of its margin. They are shown and told to assistive technology, and no part of the text.
(require racket/list racket/string "../../base/geom.rkt" "../../base/text-lib.rkt" "../../base/rich-text.rkt" "../../tree/element.rkt" "../../tree/text-decoration.rkt" "../../drawing/look.rkt"
         "../../mechanisms/text-flow.rkt" "../../mechanisms/placed-text.rkt" "../../mechanisms/page-layout.rkt" "../../runtime/element-services.rkt" "../../paint-kit/base.rkt" "state.rkt" "column.rkt" "sheets.rkt")
(provide pages-said (struct-out edge) edges-in-view)

;; The number of pages, for a person to read. While they are being worked out after an edit it is what it was, so that it does not flicker.
(define (pages-said el)
  (define p (pages-of el (flow-of el)))
  (define st (state el))
  (when (or (paged-known? p) (not (text-state-counted st))) (set-text-state-counted! st (paged-count p)))
  (text-state-counted st))

;; side: 'header or 'footer. page: from 1. bounds: the margin it is in. text: what it says
(struct edge (side page placement bounds text))
(define (edges-in-view el)
  (define on (paper el))
  (define-values (top _right bottom _left) (apply values (page-setup-margins on)))
  (define-values (tx tw) (text-column el))
  (define count (and (or (page-setup-header on) (page-setup-footer on)) (pages-said el)))
  (define (made side say page y high)
    (define v (and say (> high 0) (say page (max page count))))
    (cond
      [(or (not v) (equal? v "")) '()]
      [else
       (define f (edge-flow el v tw))
       (define rows (rows-of f))
       (define room (for/sum ([r (in-list rows)]) (flow-row-height r)))
       (define from (+ y (max 0 (floor (/ (- high room) 2)))))
       (define-values (placed _end)
         (for/fold ([placed '()] [at from] #:result (values (reverse placed) at)) ([r (in-list rows)])
           (values (cons (placed-row r tx at y (+ y high)) placed) (+ at (flow-row-height r)))))
       (list (edge side page (placement f placed) (rect tx y tw high) (string-trim (rope->string (text-flow-text f)))))]))
  (append* (for/list ([sheet (in-list (sheets-in-view el))])
             (define-values (page y) (values (add1 (car sheet)) (cdr sheet)))
             (append (made 'header (page-setup-header on) page y top)
                     (made 'footer (page-setup-footer on) page (+ y (- (page-setup-height on) bottom)) bottom)))))
;; What a text ends with after its last line break is no line of a header.
(define (rows-of f)
  (define rows (let loop ([r (flow-top-row f 0)]) (if r (cons r (loop (flow-row-after f r))) '())))
  (define end (last rows))
  (if (and (pair? (cdr rows)) (flow-line? end) (= (flow-row-start end) (flow-row-end end))) (drop-right rows 1) rows))

(define kept-most 40)
(define (edge-flow el v width)
  (define d (if (string? v) (rich-text (string->rope (string-append v "\n")) (property-set-put empty-property-set (string-length v) (add1 (string-length v)) 'align 'center)) v))
  (define ink (look-ref (element-look el) 'foreground))
  (define key (list v width (font el) ink (element-theme el)))
  (define kept (or (text-state-edges (state el)) (let ([h (make-hash)]) (set-text-state-edges! (state el) h) h)))
  (or (hash-ref kept key #f)
      (let* ([p (rich-text-properties d)]
             [f (make-text-flow (rich-text-rope d) #:theme (element-theme el) #:font (font el) #:ink ink #:width (real->double-flonum width)
                                #:spacing (property el 'line-spacing) #:sources (list (styled-text-source p) (paragraph-source p)) #:properties p)])
        (when (>= (hash-count kept) kept-most) (hash-clear! kept))
        (hash-set! kept key f)
        f)))
