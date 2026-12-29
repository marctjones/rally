#lang racket/base
;; The elements in the text, and the view's layout, which is theirs and the text's.
(require racket/list "../../base/geom.rkt" "../../tree/element.rkt" "../../mechanisms/layout.rkt" "../../mechanisms/text-flow.rkt" "../../mechanisms/placed-text.rkt" "../../mechanisms/input.rkt"
         "../../drawing/text-layout.rkt" "../../tree/text-decoration.rkt" "../../paint-kit/base.rkt" "../../paint-kit/scroll-bar.rkt"
         "../../mechanisms/accessibility.rkt" "../../drawing/look.rkt" "state.rkt" "geometry.rkt" "bar.rkt" "change.rkt" "scroll.rkt" "column.rkt" "margin.rkt")
(provide natural-size lay-out)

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
  (remove-duplicates (filter (lambda (s) (inline-view? (flow-shown-content s))) (placement-shown (placed-in-band el)))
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
          (define left (- tx 2))
          ;; on sheets that are drawn larger the element has that much more room, and its own letters stay as large as they are
          (unless (= z 1)
            (for ([e (in-list kids)] [s (in-list now)])
              (define at (inline-size (hash-ref table (view-key (flow-shown-content s)))))
              (define-values (w h) (values (* z (size-w at)) (* z (size-h at))))
              (layout-child! e (constraints w w h h))))
          ;; no further than where a press is on the scroll bar
          (layout-child! layer (constraints 0 (max 0 (min (* z (+ tw 4 (pad-x el))) (- (* z (view-width el)) (if (bar-left? el) 0 scroll-bar-reach) (* z left)))) 0 (* z (full-height el))))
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

(define (natural-size el)
  (define lines (property el 'lines))
  (define-values (_w line) (text-size "0" (font el)))
  (size 200 (if lines (+ (* 2 pad) (* lines (ceiling (* line (property el 'line-spacing))))) 100)))
(define (lay-out el c)
  (watch-document! el)
  (define s (constraints-clamp c (natural-size el)))
  (dynamic-wind (lambda () (set-text-state-laying! (state el) s)) (lambda () (settle-scroll! el) (settle-zoom! el) (settle-margin! el) (lay-inlines! el) (lay-margin! el) (measure-later! el)) (lambda () (set-text-state-laying! (state el) #f)))
  s)
