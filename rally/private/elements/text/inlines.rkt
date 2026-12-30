#lang racket/base
;; The elements in the text, and the view's layout, which is theirs and the text's.
(require racket/list racket/math "../../base/text-lib.rkt" "../../mechanisms/flow-heights.rkt" "../../mechanisms/page-layout.rkt" "../../mechanisms/text-view-state.rkt" "document.rkt" "sheets.rkt" "../../base/geom.rkt" "../../tree/element.rkt" "../../mechanisms/layout.rkt" "../../mechanisms/text-flow.rkt" "../../mechanisms/placed-text.rkt" "../../mechanisms/input.rkt"
         "../../drawing/text-layout.rkt" "../../tree/text-decoration.rkt" "../../paint-kit/base.rkt" "../../paint-kit/scroll-bar.rkt"
         "../../mechanisms/accessibility.rkt" "../../drawing/look.rkt" "state.rkt" "geometry.rkt" "bar.rkt" "change.rkt" "scroll.rkt" "column.rkt" "floats.rkt" "margin.rkt")
(require racket/runtime-path (for-syntax racket/base) "../../base/late.rkt" (only-in "../../runtime/element-services.rkt" element-after-layout!))
(module compiled-too racket/base (require (for-label (only-in "recognition.rkt"))))
(provide natural-size lay-out as-high-as-text?)

(define inlines-kept 500)
;; Holds them, over the text's column, and cuts them at its edges. It is never hit itself. A press on one of them stops
;; here: it is not for the text, which would move its caret and start a selection.
(define-element text-inlines
  #:layout (lambda (el c) (size (constraints-max-w c) (constraints-max-h c)))
  #:hit (lambda (el x y) #f)
  #:on-event (lambda (el e) (eq? (event-type e) 'pointer-down))
  #:repaint-boundary? #t)
;; The elements among them, each key once: the first is the one shown.
(define (spots el)
;; with those that stand beside the text, over all others
  (remove-duplicates (filter (lambda (s) (inline-view? (flow-shown-content s))) (append (placement-shown (placed-in-band el)) (map float-spot (floats-shown el))))
                     #:key (lambda (s) (view-key (flow-shown-content s)))))
;; Makes, lays out and places the elements of the rows in view. One that turns out another size than the rows were laid
;; out with moves the rows, and so may bring others into view: it goes round until none does.
(define (lay-inlines! el)
  (define-values (tx tw) (text-column el))
  ;; how wide the text is there: a section may have paper of its own
  (define (width-at s) (if (paper el) (flow-width-at (flow-of el) (flow-shown-from s)) tw))
  (define z (sheet-zoom el))
  (define table (inlines el))
  (let again ([n 0])
    (define now (spots el))
    (cond
      [(and (null? now) (not (text-state-layer (state el)))) (void)]
      [else
       (define layer (or (text-state-layer (state el)) (let ([l (text-inlines)]) (set-text-state-layer! (state el) l) (append-child! el l) l)))
       (define kids
         (for/list ([s (in-list now)])
           (define k (hash-ref table (view-key (flow-shown-content s)) #f))
           (define i (inline-view-inputs (flow-shown-content s)))
           (cond [k (define e (update-element! (inline-element k) i))
                    (unless (eq? e (inline-element k)) (set-inline-element! k e))
                    e]
                 [else (define e (inputs->element i))
                       (hash-set! table (view-key (flow-shown-content s)) (inline e (size 60 20)))
                       e])))
       (define away (for/first ([k (in-list (element-children layer))] #:when (and (not (memq k kids)) (holds-focus? el k))) k))
       (define all (if away (append kids (list away)) kids))
       (unless (and (= (length all) (length (element-children layer))) (andmap eq? all (element-children layer))) (set-children! layer all))
       (define changed?
         (for/fold ([changed? #f]) ([s (in-list now)] [e (in-list kids)])
           (define k (hash-ref table (view-key (flow-shown-content s))))
           (define s1 (layout-child! e (constraints 0 (max 1 (min (width-at s) (size-w (intrinsic-size e)))) 0 +inf.0)))
           (cond [(equal? s1 (inline-size k)) changed?] [else (set-inline-size! k s1) #t])))
       (cond
         [(and changed? (< n 8))
          (set-text-state-sizes! (state el) (add1 (text-state-sizes (state el))))
          (invalidate! el '(paint))
          (when (text-state-revealed? (state el)) (reveal! el))   ; it was scrolled to by sizes that were guesses
          (again (add1 n))]
         [else
          ;; what stands beside the text may be outside its column
          (define free? (and (property el 'floating) (text-flow-floats (flow-of el)) #t))
          (define left (if free? 0 (- tx 2)))
          ;; on sheets that are drawn larger the element has that much more room, and its own letters stay as large as they are
          (unless (= z 1)
            (for ([e (in-list kids)] [s (in-list now)])
              (define at (inline-size (hash-ref table (view-key (flow-shown-content s)))))
              (define-values (w h) (values (* z (size-w at)) (* z (size-h at))))
              (layout-child! e (constraints w w h h))))
          ;; no further than where a press is on the scroll bar
          (layout-child! layer (constraints 0 (max 0 (min (if free? +inf.0 (* z (+ tw 4 (pad-x el)))) (- (* z (view-width el)) (if (bar-left? el) 0 scroll-bar-reach) (* z left)))) 0 (* z (full-height el))))
          (place-child! layer (* z left) 0)
          (for ([s (in-list now)] [e (in-list kids)])
            (define at (flow-shown-bounds s))
            (set-element-text-range! e (cons (flow-shown-from s) (flow-shown-to s)))
            (place-child! e (* z (- (rect-x at) left)) (* z (rect-y at))))
          (when away
            (set-element-text-range! away #f)
            (layout-child! away (constraints 0 tw 0 +inf.0))
            (place-child! away 0 (- -10 (size-h (element-size away)))))
          (when (> (hash-count table) inlines-kept)
            (for ([(key k) (in-hash (hash-copy table))] #:unless (memq (inline-element k) all)) (hash-remove! table key)))])])))

;; Whether the view is as high as its text (#:lines 'all).
(define (as-high-as-text? el) (eq? (property el 'lines) 'all))
(define (natural-size el)
  (define lines (property el 'lines))
  (define-values (_w line) (text-size "0" (font el)))
  ;; how high the text is depends on the width that the layout gives, so for all of it this is what it takes with no line wrapped
  (define n (if (as-high-as-text? el) (rope-line-count (editor-state-text (text-view-document el))) lines))
  (size 200 (if n (+ (* 2 pad) (* n (ceiling (* line (property el 'line-spacing))))) 100)))
;; How high the view is that shows all of the text, at the width that the layout under way gives it.
(define (text-height el)
  (define f (flow-of el))
  (cond
    [(paper el)
     (define p (pages-of el f))
     (paged-measure! p (flow-afresh f) (lambda () #f))
     (exact-ceiling (* (sheet-zoom el) (desk-height el p)))]
    [else
     (define hs (heights-of el f))
     (unless (heights-known? hs) (heights-measure! hs (lambda () #f)))
     (+ (* 2 pad) (exact-ceiling (heights-total hs)))]))

;; What the program's recognizers find in what is in sight is looked for once the layout is done (rally #698). Views without any load none of that.
(define-runtime-module-path-index recognition.rkt "recognition.rkt")
(define look! #f)
(define (look-for-names! el)
  (define data (element-data el))
  (unless (hash-has-key? data 'recognizers-changed)
    (define wb (make-weak-box el))
    (hash-set! data 'recognizers-changed (lambda () (define el (weak-box-value wb)) (when el (invalidate! el '(arrange))))))
  (when (or (text-state-recognition (state el)) (recognizers-of el))
    (unless look! (set! look! (load-late recognition.rkt 'look-for-names!)))
    (element-after-layout! el (lambda () (look! el)))))

(define (lay-out el c)
  (watch-document! el)
  (define (lay-at! s) (set-text-state-laying! (state el) s))
  (look-for-names! el)
  (define (settle!) (settle-scroll! el) (settle-zoom! el) (settle-margin! el) (lay-inlines! el) (lay-margin! el))
  (define wide (size-w (constraints-clamp c (size 200 0))))
  (define (as-high) (constraints-clamp c (size wide (text-height el))))
  (dynamic-wind
   void
   (lambda ()
     (cond
       [(as-high-as-text? el)
        (lay-at! (size wide 1))
        ;; an element in the text may turn out higher than it was taken to be, and the text with it
        (let again ([s (as-high)] [n 0])
          (lay-at! s)
          (unless (text-state-unsettled? (state el)) (keep-view! el (scrolled el (view el) 0)))   ; a line that came may have moved the first out of sight
          (settle!)
          (define now (as-high))
          (unless (or (equal? now s) (= n 8)) (again now (add1 n))))]
       [else (lay-at! (constraints-clamp c (natural-size el))) (settle!)])
     (measure-later! el)
     (text-state-laying (state el)))
   (lambda () (lay-at! #f))))
