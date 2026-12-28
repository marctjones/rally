#lang racket/base
;; The text view's text column, with what is beside it, and the text laid out for it (text-flow.rkt).
(require racket/math "../../base/geom.rkt" "../../base/text-lib.rkt" "../../tree/element.rkt" "../../mechanisms/layout.rkt" "../../drawing/look.rkt" "../../drawing/font.rkt" "../../drawing/text-layout.rkt"
         "../../drawing/text-style.rkt" "../../tree/text-decoration.rkt" "../../mechanisms/text-flow.rkt" "../../mechanisms/page-layout.rkt"
         "../../mechanisms/text-view-state.rkt" (only-in "../../mechanisms/text-editing.rkt" view-composition composed-changes composed-end view-composed) "../../paint-kit/base.rkt" "../../runtime/element-services.rkt" "state.rkt" "document.rkt")
(provide sheet-zoom unzoomed zoomed-rect pad boxed? pad-x column-gap bar-width overview-width overview-shown? overview-room overview-left font digit paper wraps? gutter-columns gutter-left gutter-column view-width full-height view-height bar-left? text-column
         sheet-gap desk-width sheet-overflow sheet-left text-left shown flow-of (struct-out inline) inlines view-key)

(define pad 4)
;; A view with a border is a box to type in, with the box and the text at the same places as a text field's.
(define (boxed? el) (and (look-ref (element-look el) 'border #f) #t))
(define (pad-x el) (if (boxed? el) box-pad-x 8))
(define column-gap 8)
(define bar-width 8)
(define overview-width 72)
;; A sheet of paper has no overview.
(define (overview-shown? el) (and (property el 'overview?) (not (paper el))))
(define (overview-room el) (if (overview-shown? el) overview-width 0))
;; Where the overview starts: beside the bar, on the side away from the text.
(define (overview-left el)
  (if (bar-left? el) bar-width (- (view-width el) bar-width overview-width)))

;; How many times as large as it says the text is shown: its font, and what a rich text says of its paragraphs and tables in pixels. Not so on paper: there
;; the text is laid out as at 1, so that every line and page ends where it does then, and the sheets are drawn that many times as large.
(define (zoom-of el) (if (paper el) 1 (property el 'zoom)))
;; All places in these modules are the sheets' own. Those of the element, where the pointer is and where its children and what is told of it are, are
;; sheet-zoom times as far; the scroll bar and the painter's w and h are of the element too.
(define (sheet-zoom el) (if (paper el) (property el 'zoom) 1))
(define (unzoomed el v) (/ v (sheet-zoom el)))
(define (zoomed-rect el r)
  (define z (sheet-zoom el))
  (if (= z 1) r (rect (* z (rect-x r)) (* z (rect-y r)) (* z (rect-w r)) (* z (rect-h r)))))
(define (font el) (let ([own (look-ref (element-look el) 'font)] [zoom (zoom-of el)]) (if (= zoom 1) own (font-zoomed own zoom))))
;; One font for each: a text is laid out again for another one.
(define zoomed-fonts (make-weak-hasheq))      ; a font -> the last one made of it, as (cons zoom font)
(define (font-zoomed own zoom)
  (define last (hash-ref zoomed-fonts own #f))
  (cond [(and last (= (car last) zoom)) (cdr last)]
        [else (define f (font-with own #:size (* zoom (font-size own))))
              (hash-set! zoomed-fonts own (cons zoom f))
              f]))
(define (digit el) (let-values ([(w _h) (text-size "0" (font el))]) w))
;; The paper of a view in pages, a page-setup (page-layout.rkt), else #f; and whether its rows end at the column's edge.
(define (paper el) (property el 'pages))
(define (wraps? el) (or (paper el) (property el 'wrap?)))
;; A sheet of paper has no gutter.
(define (gutter-columns el) (if (paper el) '() (property el 'gutter)))
(define (gutter-width el)
  (for/sum ([c (in-list (gutter-columns el))]) (+ (ceiling (* (cdr c) (digit el))) column-gap)))
(define (gutter-left el) (+ (pad-x el) (if (bar-left? el) (+ bar-width (overview-room el)) 0)))
;; The gutter column at x, or #f.
(define (gutter-column el x)
  (for/fold ([left (gutter-left el)] [found #f] #:result found) ([c (in-list (gutter-columns el))])
    (define right (+ left (ceiling (* (cdr c) (digit el))) column-gap))
    (values right (or found (and (<= left x) (< x right) (car c))))))
(define (view-width el) (unzoomed el (let ([s (text-state-laying (state el))]) (if s (size-w s) (rect-w (element-bounds el))))))
(define (full-height el) (unzoomed el (let ([s (text-state-laying (state el))]) (if s (size-h s) (rect-h (element-bounds el))))))
(define (view-height el) (max 1 (- (full-height el) (if (paper el) 0 (* 2 pad)))))
;; The scroll bar is down the right side, or under direction 'rtl the left, where the gutter starts after it.
(define (bar-left? el) (eq? (property el 'direction) 'rtl))
;; (values x width): where the text's column starts, and how wide it is. On paper the first is where it is now, after any scrolling sideways.
(define (text-column el)
  (define on (paper el))
  (cond
    [on (define-values (_top right _bottom left) (apply values (sheet-margins on)))
        (values (+ (sheet-left el) left) (- (sheet-width on) left right))]
    [else
     (define left (+ (gutter-left el) (gutter-width el)))
     (define room (max 20 (- (view-width el) left (pad-x el) (if (bar-left? el) 0 (+ bar-width (overview-room el))))))
     (define most (and (property el 'measure) (* (property el 'measure) (digit el))))
     (if (and most (< most room)) (values (+ left (floor (/ (- room most) 2))) most) (values left room))]))

;; The desk that the sheets lie on: between two of them, and around them.
(define (sheet-gap el) (if (page-setup-sheet? (paper el)) 0 16))
(define (desk-width el) (- (view-width el) (if (page-setup-sheet? (paper el)) 0 (unzoomed el bar-width))))
;; How far the sheets can be scrolled sideways: not at all while a whole one is in view, which is then in the middle.
(define (sheet-overflow el) (max 0 (- (+ (sheet-width (paper el)) (* 2 (sheet-gap el))) (desk-width el))))
(define (sheet-left el)
  (define over (sheet-overflow el))
  (+ (if (bar-left? el) (unzoomed el bar-width) 0)
     (if (> over 0)
         (- (sheet-gap el) (exact-round (min over (text-view-state-scroll-x (view el)))))
         (floor (/ (- (desk-width el) (sheet-width (paper el))) 2)))))
;; Where a position 0 across a row is
(define (text-left el) (let-values ([(tx _w) (text-column el)]) (if (paper el) tx (- tx (text-view-state-scroll-x (view el))))))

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
                    (sources el) w (and (wraps? el) #t) (property el 'line-spacing) (property el 'paragraph-space) (property el 'line-after-table?) (font el) (zoom-of el) (look-ref look 'foreground) (element-theme el) (text-state-sizes (state el))))
  (define memo (text-state-flow (state el)))
  (cond
    [(and memo (= (length key) (length (car memo))) (andmap same? key (car memo))) (values (cadr memo) (cddr memo))]
    [else
     (define own (map cdr (state-decorations d)))
     (define p (text-view-state-preedit s))
     (define from (view-selection-from s))
     (define composition (view-composition s))
     (define c (and composition (composed-changes composition (editor-state-length d))))
     (define all (append own (sources el)))
     ;; the composition stands in place of the main range, so that one has no ink
     (define ink
       (let ([these (if p (filter (lambda (span) (not (= (car span) from))) inked) inked)])
         (if (null? these) '()
             (list (decoration-set (for/list ([span (in-list these)]) (style-range (car span) (cdr span) (text-style #:color sel-ink) #:priority 1001)))))))
     (define properties (if c (property-set-map (editor-state-properties d) c) (editor-state-properties d)))
     (define extra
       (append (if (= 0 (property-set-count properties)) '() (list (styled-text-source properties) (paragraph-source properties #:zoom (zoom-of el))))
               (if (and p (not (string=? (preedit-text p) "")))
                   (list (decoration-set (list (style-range from (composed-end composition) 'composition #:priority 1000)))) '())
               (if c (map-sources ink c) ink)))
     (define f
       (make-text-flow (if c (changes-apply c (editor-state-text d)) (editor-state-text d))
                       #:theme (element-theme el) #:font (font el) #:ink (look-ref look 'foreground)
                       #:width (and (wraps? el) w) #:spacing (property el 'line-spacing)
                       #:sources (append (if c (map-sources all c) all) extra) #:properties properties #:zoom (zoom-of el)
                       #:larger-space? (eq? (property el 'paragraph-space) 'larger) #:line-after-table? (and (property el 'line-after-table?) #t)
                       #:view-size (lambda (v) (known-size el v))
                       #:cache (or (text-state-cache (state el)) (let ([k (make-flow-cache)]) (set-text-state-cache! (state el) k) k))))
     (define drawn (and c (view-composed s c)))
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
