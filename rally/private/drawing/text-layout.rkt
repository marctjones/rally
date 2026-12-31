#lang racket/base
;; One paragraph of text laid out in lines (layer 0; design section 6, "Text layout"): where each character the
;; reader sees is, in any script and either direction, so that a caret, a selection and a click agree with what is
;; drawn. This module is data and pure functions over it. Shaping, which needs a font engine, is the drawing backend's
;; work (drawing/drawing-backend.rkt): it gives the lines, draws them, and says where the carets in them are.
;;
;;   (styled-run text font ink)                 a piece of the paragraph; ink is its colour. shaped-text.rkt has what else it can say
;;   (lay-out-text runs #:width #:direction #:indent #:justify?)  -> text-layout
;;   (draw-text-layout! g layout x y)           its top left corner at x, y
;;   (draw-text-layout-line! g layout i x y)    line i alone, the top of it at y
;;   (text-layout-caret l pos affinity)         -> the caret's rectangle, of width 0
;;   (text-layout-hit l x y)                    -> the position nearest a point, and its affinity
;;   (text-layout-selection l from to)          -> the rectangles a selection covers
;;   (text-layout-move l pos affinity dir)      -> the caret one step 'left or 'right as drawn
;;   (text-layout-step l pos affinity dir good?) -> the first step that way whose place is good
;;
;; Positions are characters in the paragraph's text, in logical order (the order it is read and stored in). Where a
;; left-to-right and a right-to-left run meet, and where a line wraps, one position has two places. Its affinity
;; says which: 'after is beside the character after the position, 'before beside the one before it.
(require "../base/contract.rkt" racket/string
         "color.rkt" "font.rkt" "../base/geom.rkt" "gfx.rkt" (only-in (submod "gfx.rkt" recording) draw-shaped-text!)
         "current-backend.rkt" "drawing-backend.rkt" "shaped-text.rkt")

(define affinity/c (or/c 'before 'after))
(define direction/c (or/c 'auto 'ltr 'rtl))
(define (position/c l) (integer-in 0 (string-length (text-layout-text l))))
(provide
 affinity/c
 ;; what a paragraph is made of, and what its lines are (drawing/shaped-text.rkt)
 (struct-out cluster) styled-run styled-run? styled-run-text styled-run-font styled-run-ink styled-run-underline? styled-run-underline styled-run-underline-ink
 styled-run-strike? styled-run-baseline
 box-run? make-box-run box-run-width box-run-ascent box-run-descent
 layout-line? layout-line-from layout-line-to layout-line-x layout-line-top layout-line-width layout-line-height
 layout-line-baseline layout-line-clusters
 (contract-out
  [lay-out-text (->* ((non-empty-listof styled-run?)) (#:width (or/c #f (>=/c 0)) #:direction direction/c #:indent real? #:justify? boolean?)
                     text-layout?)]
  [text-layout? (-> any/c boolean?)]
  [text-layout-text (-> text-layout? string?)]
  [text-layout-lines (-> text-layout? (listof layout-line?))]
  [text-layout-rtl? (-> text-layout? boolean?)]
  [text-layout-width (-> text-layout? (>=/c 0))]
  [text-layout-height (-> text-layout? (>=/c 0))]
  [text-layout-ink (-> text-layout? (or/c #f rgba?))]
  [text-layout-in-ink (-> (and/c text-layout? text-layout-ink) color/c text-layout?)]
  [draw-text-layout! (-> gfx? text-layout? real? real? void?)]
  [draw-text-layout-line! (->i ([g gfx?] [l text-layout?] [i (l) (integer-in 0 (sub1 (length (text-layout-lines l))))] [x real?] [y real?]) [r void?])]
  [text-layout-caret (->i ([l text-layout?] [pos (l) (position/c l)]) ([affinity affinity/c]) [r rect?])]
  [text-layout-hit (-> text-layout? real? real? (values exact-nonnegative-integer? affinity/c))]
  [text-layout-selection (->i ([l text-layout?] [from (l) (position/c l)] [to (l) (position/c l)]) [r (listof rect?)])]
  [text-layout-move (->i ([l text-layout?] [pos (l) (position/c l)] [affinity affinity/c] [direction (or/c 'left 'right)])
                         (values [new exact-nonnegative-integer?] [side affinity/c]))]
  [text-layout-step (->i ([l text-layout?] [pos (l) (position/c l)] [affinity affinity/c] [direction (or/c 'left 'right)]
                          [good? (-> exact-nonnegative-integer? affinity/c any/c)])
                         (values [new exact-nonnegative-integer?] [side affinity/c]))]
  [current-caret-order (parameter/c (or/c 'visual 'logical))]))

;; what the drawing backend made of a layout, for the test that asks the library about it
(module+ shaped (provide text-layout-shaped))

;; shaped: what the drawing backend made, as a display list holds it (drawing/shaped-text.rkt). ink: the rgba all its runs share, or #f.
;; backend: the one that shaped it, which alone can say where its carets are.
(struct text-layout (text lines rtl? width height shaped ink backend))

;; What the arrow keys follow in text of both directions: the drawn order, as on macOS and GNOME, or the reading
;; order, as on Windows.
(define current-caret-order (make-parameter (if (eq? (system-type) 'windows) 'logical 'visual)))

(define (lay-out-text runs #:width [width #f] #:direction [direction 'auto] #:indent [indent 0] #:justify? [asked? #f])
  (define justify? (and asked? width #t))     ; with no width there is nothing to fill
  (define text (string-append* (map styled-run-text runs)))
  (define ink (shared-ink runs))
  (define backend (current-drawing-backend))
  (define own (for/list ([r (in-list runs)]) (run-in-ink r (and (not ink) (parse-color (styled-run-ink r))))))
  (define-values (rtl? lines handle) ((drawing-backend-shape backend) own width direction indent justify?))
  (text-layout text lines rtl?
               (for/fold ([w 0]) ([ln (in-list lines)]) (max w (+ (layout-line-x ln) (layout-line-width ln))))
               (for/fold ([h 0]) ([ln (in-list lines)]) (max h (+ (layout-line-top ln) (layout-line-height ln))))
               (shaped-text own width direction indent justify? (drawing-backend-name backend) handle) ink backend))
;; The rgba all runs are drawn in, or #f when they differ.
(define (shared-ink runs)
  (define first-ink (styled-run-ink (car runs)))
  (and (for/and ([r (in-list (cdr runs))]) (or (eq? (styled-run-ink r) first-ink) (equal? (color->hex (styled-run-ink r)) (color->hex first-ink))))
       (parse-color first-ink)))
;; l, whose runs share one ink, in another: nothing is laid out again.
(define (text-layout-in-ink l ink)
  (struct-copy text-layout l [ink (parse-color ink)]))

(define (draw-text-layout! g l x y) (draw-shaped-text! g (text-layout-shaped l) #f x y (text-layout-ink l)))
;; Shaped text draws a line from the left end of its baseline.
(define (draw-text-layout-line! g l i x y)
  (define ln (list-ref (text-layout-lines l) i))
  (draw-shaped-text! g (text-layout-shaped l) i
                     (+ x (layout-line-x ln)) (+ y (- (layout-line-baseline ln) (layout-line-top ln))) (text-layout-ink l)))

;; ---- the caret ------------------------------------------------------------------------------------
;; Where a caret can stand is the drawing backend's to say, of what it shaped: Skia's library works it out once for a paragraph
;; (native/rally-skia/src/stops.rs has the rules, and rally-tests/rally-text-geometry-compare-test.rkt has them in Racket, to compare).

(define (handle-of l) (shaped-text-handle (text-layout-shaped l)))

(define (text-layout-caret l pos [affinity 'after])
  ((drawing-backend-caret (text-layout-backend l)) (handle-of l) pos affinity))

(define (text-layout-hit l x y)
  ((drawing-backend-hit (text-layout-backend l)) (handle-of l) x y))

(define (text-layout-selection l from to)
  ((drawing-backend-range-rects (text-layout-backend l)) (handle-of l) (min from to) (max from to)))

;; One step over the character drawn beside the caret. The caret then belongs to the character it stepped over, so
;; the next step goes on the same way even where two directions meet. Past the end of a wrapped line it goes on at
;; the next line in reading order; at the paragraph's end it stays.
(define (text-layout-move l pos affinity direction)
  (define-values (q side _stepped?) ((drawing-backend-step (text-layout-backend l)) (handle-of l) pos affinity direction 1))
  (values q side))

;; The first of the steps that way whose place is good, or where it was when none is. The steps are counted from where the caret was
;; and not from place to place, so they end: two drawn places may be one position.
(define (text-layout-step l pos affinity direction good?)
  (define step (drawing-backend-step (text-layout-backend l)))
  (define handle (handle-of l))
  (let loop ([n 1])
    (define-values (q side stepped?) (step handle pos affinity direction n))
    (if (or (not stepped?) (good? q side)) (values q side) (loop (add1 n)))))
