#lang racket/base
;; The headers and footers of a text view's pages (rally #436): what the page-setup says for each page in view, laid out in a flow of its own as
;; wide as the text and set in the middle of its margin; or up to three beside one another (page-line). They are shown and told to assistive technology, and no part of the text.
(require racket/list racket/string "../../base/geom.rkt" "../../base/text-lib.rkt" "../../base/rich-text.rkt" "../../tree/element.rkt" "../../tree/text-decoration.rkt" "../../drawing/look.rkt"
         "../../mechanisms/text-flow.rkt" "../../mechanisms/placed-text.rkt" "../../mechanisms/page-layout.rkt" "../../runtime/element-services.rkt" "../../paint-kit/base.rkt" "state.rkt" "column.rkt" "sheets.rkt")
(provide pages-said (struct-out edge) edges-in-view)

;; The number of pages, for a person to read. While they are being worked out after an edit it is what it was, so that it does not flicker.
(define (pages-said el)
  (define p (pages-of el (flow-of el)))
  (define st (state el))
  (when (or (paged-known? p) (not (text-state-counted st))) (set-text-state-counted! st (paged-count p)))
  (text-state-counted st))

;; side: 'header or 'footer. part: 'whole, or 'left, 'middle or 'right of a page-line. page: from 1. bounds: the margin it is in, a page-line's as wide as they are. text: what it says
(struct edge (side part page placement bounds text))
(define (edges-in-view el)
  (define on (paper el))
  (define-values (top _right bottom _left) (apply values (sheet-margins on)))
  (define-values (tx tw) (text-column el))
  (define count (and (or (page-setup-header on) (page-setup-footer on)) (pages-said el)))
  (define (made side say page y high)
    (define v (and say (> high 0) (say page (max page count))))
    (define parts (laid-out-parts el (if (page-line? v) v (page-line #:middle v)) (page-line? v) tw))
    ;; one below another they stand in the middle of the margin, their first lines on one line
    (define lowest (for/fold ([y 0]) ([p (in-list parts)]) (max y (part-baseline p))))
    (define room (for/fold ([h 0]) ([p (in-list parts)]) (max h (+ (- lowest (part-baseline p)) (part-height p)))))
    (define from (+ y (max 0 (floor (/ (- high room) 2)))))
    (for/list ([p (in-list parts)])
      (define-values (placed _end)
        (for/fold ([placed '()] [at (+ from (- lowest (part-baseline p)))] #:result (values (reverse placed) at)) ([r (in-list (part-rows p))] [x (in-list (part-places p))])
          (values (cons (placed-row r (+ tx x) at y (+ y high)) placed) (+ at (flow-row-height r)))))
      (edge side (part-name p) page (placement (part-flow p) placed) (if (eq? (part-name p) 'whole) (rect tx y tw high) (rect (+ tx (part-from p)) y (max 0 (- (part-to p) (part-from p))) high))
            (string-trim (rope->string (text-flow-text (part-flow p)))))))
  (append* (for/list ([sheet (in-list (sheets-in-view el))])
             (define-values (page y) (values (add1 (car sheet)) (cdr sheet)))
             (append (made 'header (page-setup-header on) page y top)
                     (made 'footer (page-setup-footer on) page (+ y (- (sheet-height on) bottom)) bottom)))))

;; A part of a header, laid out. places: how far right of the text's left edge each of its rows starts
(struct part (name flow rows places))
(define (part-height p) (for/sum ([r (in-list (part-rows p))]) (flow-row-height r)))
(define (part-baseline p) (let ([r (car (part-rows p))]) (if (flow-line? r) (flow-row-baseline r) 0)))
;; The parts of a page-line are as wide as the text while they leave each other room. Else they wrap: one that needs less than its
;; share has what it needs, and the others what is left. One that is no page-line
;; has the whole width, and says itself where it stands.
(define (laid-out-parts el line apart? width)
  (define said (filter (lambda (name+v) (and (cdr name+v) (not (equal? (cdr name+v) ""))))
                       (list (cons 'left (page-line-left line)) (cons 'middle (page-line-middle line)) (cons 'right (page-line-right line)))))
  (define (lay wide-of)     ; wide-of: a part's name -> how wide it may be
    (for/list ([name+v (in-list said)])
      (define f (edge-flow el (cdr name+v) (max 1 (wide-of (car name+v))) (not apart?)))
      (define rows (rows-of f))
      (define (place r)
        (define-values (left right) (extent r))
        (case (car name+v) [(left) (- left)] [(right) (- width right)] [else (/ (- width left right) 2)]))
      (if apart? (part (car name+v) f rows (map place rows)) (part 'whole f rows (map (lambda (_r) 0) rows)))))
  (define whole (lay (lambda (_name) width)))
  (if (or (not apart?) (null? said) (null? (cdr said))
          (for/and ([a (in-list whole)] [b (in-list (cdr whole))]) (<= (+ (part-to a) between) (part-from b))))
      whole
      (let* ([needs (lambda (name) (for/first ([p (in-list whole)] #:when (eq? (part-name p) name)) (ceiling (- (part-to p) (part-from p)))))]
             [half (/ (- width between) 2)] [third (/ (- width (* 2 between)) 3)]
             [sides (max (or (needs 'left) 0) (or (needs 'right) 0))])
        (define (other name) (or (needs (if (eq? name 'left) 'right 'left)) 0))
        (define middle (and (needs 'middle) (min (needs 'middle) (max third (- width (* 2 (+ sides between)))))))
        (lay (lambda (name)
               (cond [(eq? name 'middle) middle]
                     [middle (/ (- width middle (* 2 between)) 2)]
                     [else (max half (- width between (other name)))]))))))
;; where a part's rows begin and end
(define (part-from p) (for/fold ([x +inf.0]) ([r (in-list (part-rows p))] [at (in-list (part-places p))]) (let-values ([(left _right) (extent r)]) (min x (+ at left)))))
(define (part-to p) (for/fold ([x 0]) ([r (in-list (part-rows p))] [at (in-list (part-places p))]) (let-values ([(_left right) (extent r)]) (max x (+ at right)))))
(define between 8)
;; where what a row shows begins and ends
(define (extent r) (if (flow-line? r) (values (flow-row-left r) (flow-row-width r)) (values 0 (flow-row-right r))))
;; What a text ends with after its last line break is no line of a header.
(define (rows-of f)
  (define rows (let loop ([r (flow-top-row f 0)]) (if r (cons r (loop (flow-row-after f r))) '())))
  (define end (last rows))
  (if (and (pair? (cdr rows)) (flow-line? end) (= (flow-row-start end) (flow-row-end end))) (drop-right rows 1) rows))

(define kept-most 200)
;; v laid out: an editor state with what its own providers decorate it with, as in a view of its own. centred?: whether a string is
(define (edge-flow el v width centred?)
  (define d (if (and (string? v) centred?) (rich-text (string->rope (string-append v "\n")) (property-set-put empty-property-set (string-length v) (add1 (string-length v)) 'align 'center)) (if (string? v) (rich-text (string->rope v) empty-property-set) v)))
  (define ink (look-ref (element-look el) 'foreground))
  (define key (list v width centred? (font el) ink (element-theme el) (property el 'line-spacing) (property el 'paragraph-space)))
  (define kept (or (text-state-edges (state el)) (let ([h (make-hash)]) (set-text-state-edges! (state el) h) h)))
  (or (hash-ref kept key #f)
      (let* ([shown? (editor-state? d)]
             [p (if shown? (editor-state-properties d) (rich-text-properties d))]
             [own (if shown? (map cdr (state-decorations d)) '())]
             [f (make-text-flow (if shown? (editor-state-text d) (rich-text-rope d)) #:theme (element-theme el) #:font (font el) #:ink ink #:width (real->double-flonum width)
                                #:spacing (property el 'line-spacing) #:sources (append own (list (styled-text-source p) (paragraph-source p))) #:properties p
                                #:larger-space? (eq? (property el 'paragraph-space) 'larger))])
        (when (>= (hash-count kept) kept-most) (hash-clear! kept))
        (hash-set! kept key f)
        f)))
