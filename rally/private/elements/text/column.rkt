#lang racket/base
;; The text view's text column, with what is beside it, and the text laid out for it (text-flow.rkt).
(require racket/math "../../base/geom.rkt" "../../base/text-lib.rkt" "../../tree/element.rkt" (only-in "../../tree/floating.rkt" floating?) (only-in "../../tree/action.rkt" perform) "../../mechanisms/layout.rkt" "../../drawing/look.rkt" "../../drawing/font.rkt" "../../drawing/text-layout.rkt"
         "../../drawing/text-style.rkt" "../../tree/text-decoration.rkt" "../../mechanisms/text-flow.rkt" (only-in "../../mechanisms/flow-heights.rkt" flow-heights-flow) "../../mechanisms/text-floats.rkt" "../../mechanisms/page-layout.rkt"
         "../../mechanisms/text-view-state.rkt" (only-in "../../mechanisms/text-editing.rkt" view-composition composed-changes composed-end view-composed) "../../paint-kit/base.rkt" "../../runtime/element-services.rkt" "state.rkt" "document.rkt")
(provide sheet-zoom unzoomed zoomed-rect pad boxed? pad-x column-gap bar-width font digit paper wraps? gutter-columns gutter-left gutter-column view-width full-height view-height bar-left? text-room
         sheet-text-width sections-of sections text-left shown floats-of beside-text flow-of (struct-out inline) inlines view-key)

(define pad 4)
;; A view with a border is a box to type in, with the box and the text at the same places as a text field's.
(define (boxed? el) (and (look-ref (element-look el) 'border #f) #t))
(define (pad-x el) (if (boxed? el) box-pad-x 8))
(define column-gap 8)
(define bar-width 8)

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
(define (font el [look (element-look el)]) (let ([own (look-ref look 'font)] [zoom (zoom-of el)]) (if (= zoom 1) own (font-zoomed own zoom))))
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
(define (gutter-left el) (+ (pad-x el) (if (bar-left? el) bar-width 0)))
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
;; (values x width): where the text's column starts, and how wide it is, in a view without paper.
(define (text-room el)
  (define left (+ (gutter-left el) (gutter-width el)))
  (define room (max 20 (- (view-width el) left (pad-x el) (if (bar-left? el) 0 bar-width))))
  (define most (and (property el 'measure) (* (property el 'measure) (digit el))))
  (if (and most (< most room)) (values (+ left (floor (/ (- room most) 2))) most) (values left room)))

;; How wide the text is on a sheet of this page-setup
(define (sheet-text-width setup) (let ([m (sheet-margins setup)]) (- (sheet-width setup) (cadddr m) (cadr m))))

;; The sections of the text of a flow, or of one that is to be made (page-layout.rkt).
(define (sections-of el text properties)
  (define kept (text-state-sections (state el)))
  (define on (paper el))
  (if (and kept (eq? (vector-ref kept 0) text) (eq? (vector-ref kept 1) properties) (eq? (vector-ref kept 2) on))
      (vector-ref kept 3)
      (let ([found (sections-in text properties on)])
        (set-text-state-sections! (state el) (vector text properties on found))
        found)))
(define (sections el) (let ([f (flow-of el)]) (sections-of el (text-flow-text f) (text-flow-properties f))))
;; Where a position 0 across a row is, in a view without paper
(define (text-left el) (let-values ([(tx _w) (text-room el)]) (- tx (text-view-state-scroll-x (view el)))))

;; ---- the text laid out ------------------------------------------------------------------------------

;; The document as shown: with an input method's composition in place of the selection. -> flow, state to draw.
(define (shown el)
  (define d (text-view-document el)) (define s (view el))
  (define on (paper el))
  ;; the constraints may say 300 and the bounds 300.0, which is one flow. On paper of more than one kind the widths follow from the setup and the text
  (define w (if on (and (hash-empty? (page-setup-sections on)) (sections-width (vector-immutable (section 0 #f on)))) (let-values ([(_x room) (text-room el)]) (real->double-flonum room))))
  (define look (element-look el))
  ;; what is selected, where its ink is another than the text's. This is asked for some hundred times a frame, so the selection's look only where something is
  (define spans (if (active? el) (selected-spans s) '()))
  (define sel-ink (and (pair? spans) (look-ref (element-look el 'selection) 'foreground #f)))
  (define inked (if (equal? sel-ink (look-ref look 'foreground)) '() spans))
  (define key (list (text-view-document el) (text-view-state-preedit s) (and (text-view-state-preedit s) (view-selection-from s)) (and (pair? inked) (cons sel-ink inked))
                    (sources el) (or w on) (and (wraps? el) #t) (property el 'line-spacing) (property el 'paragraph-space) (property el 'line-after-table?) (property el 'floating) (font el look) (zoom-of el) (look-ref look 'foreground) (element-theme el) (text-state-sizes (state el))))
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
     (define text (if c (changes-apply c (editor-state-text d)) (editor-state-text d)))
     (define f
       (make-text-flow text
                       #:theme (element-theme el) #:font (font el look) #:ink (look-ref look 'foreground)
                       #:width (and (wraps? el) (or w (sections-width (sections-of el text properties)))) #:spacing (property el 'line-spacing)
                       #:sources (append (if c (map-sources all c) all) extra) #:properties properties #:zoom (zoom-of el)
                       #:larger-space? (eq? (property el 'paragraph-space) 'larger) #:line-after-table? (and (property el 'line-after-table?) #t)
                       #:floats (and (property el 'floating) (text-floats el text properties)) #:view-size (lambda (v) (known-size el v))
                       #:after (and memo (let ([old (cadr memo)]) (cons old (led-to el old text))))
                       #:cache (or (text-state-cache (state el)) (let ([k (make-flow-cache)]) (set-text-state-cache! (state el) k) k))))
     (define drawn (and c (view-composed s c)))
     (set-text-state-flow! (state el) (cons key (cons f drawn)))
     (values f drawn)]))
;; The change set from the text of the flow before to this one: the edits themselves, where they were kept for the heights since that flow.
(define (led-to el old text)
  (define held (text-state-heights (state el)))
  (define c (and held (eq? (flow-heights-flow (heights-of-flow held)) old) (eq? text (editor-state-text (text-view-document el))) (heights-edits held)))
  (define before (text-flow-text old))
  (cond [(eq? before text) (changes-empty (rope-length text))]
        [(and c (= (changes-length c) (rope-length before)) (= (changes-new-length c) (rope-length text))) c]
        [else (changes-between before text)]))
;; What stands beside the text (rally #537), as its flow takes it, or #f where nothing does. column: as floats-in has it; the rest as make-floats has it
(define (floats-of el text properties column most starts-page? key)
  (define say (property el 'floating))
  (define (asked name)
    (perform #:default #f #:element el #:kind 'layout #:name 'floating
             (lambda () (define v (say name)) (if (or (not v) (floating? v)) v (element-error el (raise-result-error 'text-view "(or/c #f floating?) from #:floating" v))))))
  (define all (if say (floats-in text properties asked (lambda (v) (known-size el v)) column) '()))
  (and (pair? all) (make-floats all #:most most #:starts-page? starts-page? #:key key)))
(define (text-floats el text properties)
  (define on (paper el))
  (cond
    [on
     (define found (sections-of el text properties))
     (define (setup-at at) (section-setup (for/last ([s (in-vector found)] #:when (<= (section-start s) at)) s)))
     (define (column at)
       (define setup (setup-at at))
       (define-values (before wide) (beside-text setup))
       (define right (cadr (sheet-margins setup)))
       (values (- wide before right) before wide))
     (define most (for/fold ([most +inf.0]) ([s (in-vector found)]) (define setup (section-setup s)) (define m (sheet-margins setup)) (min most (- (sheet-height setup) (car m) (caddr m)))))
     (floats-of el text properties column most (page-starts text properties found) (cons on (for/list ([s (in-vector found)]) (section-name s))))]
    [else
     (define-values (_x room) (text-room el))
     (floats-of el text properties (lambda (_at) (values room 0 room)) #f #f #f)]))
;; -> how far the text is from the left edge of such paper, and how wide that is
(define (beside-text setup) (values (cadddr (sheet-margins setup)) (sheet-width setup)))
(define (sections-width sections)
  (define w (sections-widths sections))
  (if (vector? w) (for/vector ([s (in-vector w)]) (cons (car s) (real->double-flonum (cdr s)))) (real->double-flonum w)))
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
