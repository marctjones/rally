#lang racket/base
;; Where things are in a text view: its text column, the text laid out for it, and the rows in view as a placement (placed-text.rkt).
;; Whatever is asked of a place, by the pointer, the painter, a program or assistive technology, is asked of that placement.
(require racket/math "../../base/geom.rkt" "../../base/text-lib.rkt" "../../tree/element.rkt" "../../mechanisms/layout.rkt" "../../drawing/look.rkt" "../../drawing/text-layout.rkt"
         "../../drawing/text-style.rkt" "../../tree/text-decoration.rkt" "../../mechanisms/text-flow.rkt" "../../mechanisms/placed-text.rkt"
         "../../mechanisms/text-view-state.rkt" "../../paint-kit/base.rkt" "../../runtime/element-services.rkt" "state.rkt" "document.rkt")
(provide pad boxed? pad-x column-gap bar-width font digit gutter-left gutter-column view-width full-height view-height bar-left? text-column
         shown flow-of (struct-out inline) inlines view-key placed position-at range-bounds
         text-view-position-rect text-view-range-rects text-view-position-at)

(define pad 4)
;; A view with a border is a box to type in, with the box and the text at the same places as a text field's.
(define (boxed? el) (and (look-ref (element-look el) 'border #f) #t))
(define (pad-x el) (if (boxed? el) box-pad-x 8))
(define column-gap 8)
(define bar-width 8)

(define (font el) (look-ref (element-look el) 'font))
(define (digit el) (let-values ([(w _h) (text-size "0" (font el))]) w))
(define (gutter-width el)
  (for/sum ([c (in-list (property el 'gutter))]) (+ (ceiling (* (cdr c) (digit el))) column-gap)))
(define (gutter-left el) (+ (pad-x el) (if (bar-left? el) bar-width 0)))
;; The gutter column at x, or #f.
(define (gutter-column el x)
  (for/fold ([left (gutter-left el)] [found #f] #:result found) ([c (in-list (property el 'gutter))])
    (define right (+ left (ceiling (* (cdr c) (digit el))) column-gap))
    (values right (or found (and (<= left x) (< x right) (car c))))))
(define (view-width el) (let ([s (text-state-laying (state el))]) (if s (size-w s) (rect-w (element-bounds el)))))
(define (full-height el) (let ([s (text-state-laying (state el))]) (if s (size-h s) (rect-h (element-bounds el)))))
(define (view-height el) (max 1 (- (full-height el) (* 2 pad))))
;; The scroll bar is down the right side, or under direction 'rtl the left, where the gutter starts after it.
(define (bar-left? el) (eq? (property el 'direction) 'rtl))
;; (values x width): where the text's column starts, and how wide it is
(define (text-column el)
  (define left (+ (gutter-left el) (gutter-width el)))
  (define room (max 20 (- (view-width el) left (pad-x el) (if (bar-left? el) 0 bar-width))))
  (define most (and (property el 'measure) (* (property el 'measure) (digit el))))
  (if (and most (< most room)) (values (+ left (floor (/ (- room most) 2))) most) (values left room)))

;; ---- the text laid out ------------------------------------------------------------------------------

;; The document as shown: with an input method's composition in place of the selection. -> flow, state to draw.
(define (shown el)
  (define d (text-view-document el)) (define s (view el))
  (define-values (_x room) (text-column el))
  (define w (real->double-flonum room))   ; the constraints may say 300 and the bounds 300.0, which is one flow
  (define look (element-look el))
  (define sel-ink (look-ref (element-look el 'selection) 'foreground #f))
  ;; what is selected, where its ink is another than the text's
  (define inked (if (and (active? el) (not (equal? sel-ink (look-ref look 'foreground)))) (selected-spans s) '()))
  (define key (list (text-view-document el) (text-view-state-preedit s) (and (text-view-state-preedit s) (view-selection-from s)) (and (pair? inked) (cons sel-ink inked))
                    (sources el) w (property el 'wrap?) (property el 'line-spacing) (font el) (look-ref look 'foreground) (element-theme el) (text-state-sizes (state el))))
  (define memo (text-state-flow (state el)))
  (cond
    [(and memo (= (length key) (length (car memo))) (andmap same? key (car memo))) (values (cadr memo) (cddr memo))]
    [else
     (define own (map cdr (state-decorations d)))
     (define p (text-view-state-preedit s))
     (define from (view-selection-from s))
     (define c (and p (changes-single (editor-state-length d) from (view-selection-to s) (preedit-text p))))
     (define all (append own (sources el)))
     ;; the composition stands in place of the main range, so that one has no ink
     (define ink
       (let ([these (if p (filter (lambda (span) (not (= (car span) from))) inked) inked)])
         (if (null? these) '()
             (list (decoration-set (for/list ([span (in-list these)]) (style-range (car span) (cdr span) (text-style #:color sel-ink) #:priority 1001)))))))
     (define properties (if c (property-set-map (editor-state-properties d) c) (editor-state-properties d)))
     (define extra
       (append (if (= 0 (property-set-count properties)) '() (list (styled-text-source properties) (paragraph-source properties)))
               (if (and p (not (string=? (preedit-text p) "")))
                   (list (decoration-set (list (style-range from (+ from (string-length (preedit-text p))) 'composition #:priority 1000)))) '())
               (if c (map-sources ink c) ink)))
     (define f
       (make-text-flow (if c (changes-apply c (editor-state-text d)) (editor-state-text d))
                       #:theme (element-theme el) #:font (font el) #:ink (look-ref look 'foreground)
                       #:width (and (property el 'wrap?) w) #:spacing (property el 'line-spacing)
                       #:sources (append (if c (map-sources all c) all) extra) #:properties properties
                       #:view-size (lambda (v) (known-size el v))
                       #:cache (or (text-state-cache (state el)) (let ([k (make-flow-cache)]) (set-text-state-cache! (state el) k) k))))
     (define drawn (and p (view-composing (view-map s c) (+ from (min (preedit-start p) (string-length (preedit-text p)))))))
     (set-text-state-flow! (state el) (cons key (cons f drawn)))
     (values f drawn)]))
(define (same? a b) (or (eq? a b) (and (or (pair? a) (number? a)) (equal? a b))))
(define (flow-of el) (let-values ([(f _s) (shown el)]) f))

;; What is kept of each, by its key: the element, and the size it was last laid out at.
(struct inline (element size) #:mutable)
(define (inlines el) (or (text-state-inlines (state el)) (let ([h (make-hash)]) (set-text-state-inlines! (state el) h) h)))
(define (view-key v) (inputs-key (inline-view-inputs v)))
;; What the rows are laid out with. One not made yet is taken for a small button.
(define (known-size el v)
  (define k (hash-ref (inlines el) (view-key v) #f))
  (if k (values (size-w (inline-size k)) (size-h (inline-size k))) (values 60 20)))

;; ---- the rows in view -------------------------------------------------------------------------------

;; Those that show, where the scroll puts them; and on to y, a place above or below the view.
(define (placed el #:to [y 0])
  (define-values (f drawn) (shown el))
  (define s (view el))
  (define-values (tx _w) (text-column el))
  (scroll-placement f (text-view-state-top s) (exact-round (text-view-state-offset s)) (- tx (text-view-state-scroll-x (or drawn s))) pad
                    (min 0 y) (max (full-height el) (add1 y))))
;; -> the position nearest a point, and its affinity
(define (position-at el x y) (placement-position-at (placed el #:to y) x y))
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
