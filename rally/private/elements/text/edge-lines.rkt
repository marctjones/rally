#lang racket/base
;; What a header or a footer of a text view's pages says, laid out in a flow of its own as wide as the text; or up to three beside one another (page-line). How high
;; it is says how much of the page is left (sheets.rkt), and edges.rkt puts it in its place.
(require racket/list "../../base/text-lib.rkt" "../../base/rich-text.rkt" "../../tree/element.rkt" "../../tree/text-decoration.rkt" "../../drawing/look.rkt"
         "../../mechanisms/text-flow.rkt" "../../mechanisms/page-layout.rkt" "../../runtime/element-services.rkt" "../../paint-kit/base.rkt" "state.rkt" "column.rkt")
(provide foot-rows foot-flow edge-parts parts-baseline parts-height part-name part-flow part-rows part-places part-baseline part-from part-to)

;; A part of a header, laid out. places: how far right of the text's left edge each of its rows starts
(struct part (name flow rows places))
(define (part-height p) (for/sum ([r (in-list (part-rows p))]) (flow-row-height r)))
(define (part-baseline p) (let ([r (car (part-rows p))]) (if (flow-line? r) (flow-row-baseline r) 0)))
;; Those that stand beside one another have their first lines on one line, so together they may be higher than each is.
(define (parts-baseline parts) (for/fold ([y 0]) ([p (in-list parts)]) (max y (part-baseline p))))
(define (parts-height parts)
  (define lowest (parts-baseline parts))
  (for/fold ([h 0]) ([p (in-list parts)]) (max h (+ (- lowest (part-baseline p)) (part-height p)))))
;; What a header or a footer said, v, in its parts. setup: of the page, on whose paper pictures may stand (rally #537)
(define (edge-parts el v width setup)
  (cond [(not v) '()]
        [(page-line? v) (laid-out-parts el (list (cons 'left (page-line-left v)) (cons 'middle (page-line-middle v)) (cons 'right (page-line-right v))) #t width setup)]
        [else (laid-out-parts el (list (cons 'middle v)) #f width setup)]))
;; The parts of a page-line are as wide as the text while they leave each other room. Else they wrap: one that needs less than its
;; share has what it needs, and the others what is left. One that is no page-line
;; has the whole width, and says itself where it stands.
(define (laid-out-parts el parts apart? width setup)
  (define said (filter (lambda (name+v) (and (cdr name+v) (not (equal? (cdr name+v) "")))) parts))
  (define (lay wide-of)     ; wide-of: a part's name -> how wide it may be
    (for/list ([name+v (in-list said)])
      (define f (edge-flow el (cdr name+v) (max 1 (wide-of (car name+v))) (not apart?) setup))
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


;; ---- at a page's foot ---------------------------------------------------------------------------------

;; What stands at the foot of a page (page-foot.rkt): v laid out as wide as the text, with a string at the left
(define (foot-flow el v width setup) (edge-flow el v width #f setup))
(define (foot-rows el v width setup) (rows-of (foot-flow el v width setup)))

(define kept-most 200)
;; v laid out: an editor state with what its own providers decorate it with, as in a view of its own. centred?: whether a string is
(define (edge-flow el v0 width centred? setup)
  (define v (if (margin-text? v0) (margin-text-document v0) v0))
  (define decorations (if (margin-text? v0) (let ([d (margin-text-decorations v0)]) (if (list? d) d (list d))) '()))
  (define d (if (and (string? v) centred?) (rich-text (string->rope (string-append v "\n")) (property-set-put empty-property-set (string-length v) (add1 (string-length v)) 'align 'center)) (if (string? v) (rich-text (string->rope v) empty-property-set) v)))
  (define ink (look-ref (element-look el) 'foreground))
  (define-values (before paper) (beside-text setup))
  (define key (list v decorations width centred? (font el) ink (element-theme el) (property el 'line-spacing) (property el 'paragraph-space) (and (property el 'floating) (list (property el 'floating) before paper))))
  (define kept (or (text-state-edges (state el)) (let ([h (make-hash)]) (set-text-state-edges! (state el) h) h)))
  (or (hash-ref kept key #f)
      (let* ([shown? (editor-state? d)]
             [p (if shown? (editor-state-properties d) (rich-text-properties d))]
             [own (if shown? (map cdr (state-decorations d)) '())]
             [t (if shown? (editor-state-text d) (rich-text-rope d))]
             [f (make-text-flow t #:floats (floats-of el t p (lambda (_at) (values width before paper)) #f #f #f) #:theme (element-theme el) #:font (font el) #:ink ink #:width (real->double-flonum width)
                                #:spacing (property el 'line-spacing) #:sources (append own decorations (list (styled-text-source p) (paragraph-source p))) #:properties p
                                #:larger-space? (eq? (property el 'paragraph-space) 'larger))])
        (when (>= (hash-count kept) kept-most) (hash-clear! kept))
        (hash-set! kept key f)
        f)))
