#lang racket/base
;; One paragraph of text laid out in lines (layer 0; design section 6, "Text layout"): where each character the
;; reader sees is, in any script and either direction, so that a caret, a selection and a click agree with what is
;; drawn. This module is data and pure functions over it. Shaping, which needs a font engine, is a text-shaper's
;; work (pango-text.rkt is one); a shaper gives the glyph clusters of each line and draws them, no more.
;;
;;   (styled-run text font ink #:underline? #f)   a piece of the paragraph; ink is its colour
;;   (lay-out-text shaper runs #:width #:direction)  -> text-layout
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
(require racket/contract/base racket/list racket/promise racket/string
         "color.rkt" "font.rkt" "geom.rkt" "gfx.rkt" (only-in (submod "gfx.rkt" recording) draw-or-record!) (only-in "text-lib.rkt" grapheme-floor grapheme-next grapheme-previous))

(define affinity/c (or/c 'before 'after))
(define direction/c (or/c 'auto 'ltr 'rtl))
(define paragraph/c (flat-named-contract 'text-without-line-breaks
                                         (lambda (s) (and (string? s) (not (for/or ([c (in-string s)]) (memv c '(#\newline #\return #\u2028 #\u2029))))))))
(define (position/c l) (integer-in 0 (string-length (text-layout-text l))))
(provide
 affinity/c
 (struct-out cluster)   ; checks its fields itself: a paragraph has one for each character
 (contract-out
  [rename make-styled-run styled-run (->* (paragraph/c font? color/c) (#:underline? boolean?) styled-run?)]
  [styled-run? (-> any/c boolean?)]
  [styled-run-text (-> styled-run? paragraph/c)]
  [styled-run-font (-> styled-run? font?)]
  [styled-run-ink (-> styled-run? color/c)]
  [styled-run-underline? (-> styled-run? boolean?)]
  [box-run? (-> any/c boolean?)]
  [make-box-run (->i ([font font?] [ink color/c] [width (>=/c 0)] [ascent real?] [descent (ascent) (>=/c (- ascent))]) [r box-run?])]
  [box-run-width (-> box-run? (>=/c 0))]
  [box-run-ascent (-> box-run? real?)]
  [box-run-descent (-> box-run? real?)]
  [layout-line? (-> any/c boolean?)]
  [make-layout-line (-> exact-nonnegative-integer? exact-nonnegative-integer? real? real? (>=/c 0) (>=/c 0) real?
                        (or/c vector? (promise/c vector?)) layout-line?)]
  [layout-line-from (-> layout-line? exact-nonnegative-integer?)]
  [layout-line-to (-> layout-line? exact-nonnegative-integer?)]
  [layout-line-x (-> layout-line? real?)]
  [layout-line-top (-> layout-line? real?)]
  [layout-line-width (-> layout-line? (>=/c 0))]
  [layout-line-height (-> layout-line? (>=/c 0))]
  [layout-line-baseline (-> layout-line? real?)]
  [layout-line-clusters (-> layout-line? vector?)]
  [struct text-shaper ([name symbol?]
                       [shape (-> (listof styled-run?) (or/c #f (>=/c 0)) direction/c real? boolean?
                                  (values boolean? (listof layout-line?) any/c))]
                       [draw (-> gfx? any/c (or/c #f exact-nonnegative-integer?) real? real? (or/c #f rgba?) any)])]
  [lay-out-text (->* (text-shaper? (non-empty-listof styled-run?)) (#:width (or/c #f (>=/c 0)) #:direction direction/c #:indent real?)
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

(struct styled-run (text font ink underline?) #:transparent)
(define (make-styled-run text font ink #:underline? [underline? #f]) (styled-run text font ink underline?))
;; A run that is room for something else, an image or an element: one character, U+FFFC, that takes this much place and
;; draws nothing. Its font and ink are those of the text around it.
(struct box-run styled-run (width ascent descent) #:transparent)
(define (make-box-run font ink width ascent descent) (box-run "\uFFFC" font ink #f width ascent descent))
;; One character as the reader sees it (a grapheme cluster), at x from the paragraph's left edge.
(struct cluster (from to x w rtl?) #:transparent
  #:guard (lambda (from to x w rtl? who)
            (unless (and (exact-nonnegative-integer? from) (exact-nonnegative-integer? to) (real? x) (real? w) (>= w 0) (boolean? rtl?))
              (raise-argument-error who "two positions, a real x, a width of 0 or more and a boolean" (list from to x w rtl?)))
            (values from to x w rtl?)))
;; x: where the line's text starts. clusters: a vector in the order they are drawn, left to right, or a promise of one:
;; a label is measured and drawn without them, and reading them costs as much again as the shaping (#173).
(struct layout-line (from to x top width height baseline clusters*) #:constructor-name make-layout-line #:omit-define-syntaxes)
(define (layout-line-clusters ln) (force (layout-line-clusters* ln)))
;; A line of a text-layout. in-order?*: a promise of whether its clusters, from left to right, are in the text's order.
(struct cut-line (in-order?*) #:super struct:layout-line)
;; shape: runs, wrap width, direction, indent and whether the runs share one ink, to whether the paragraph is right to
;; left, its lines and a handle. A handle does not hold a shared ink, so that one serves a label in every colour.
;; draw: a surface, the handle, a line's index or #f for all, a place, and the shared ink or #f.
(struct text-shaper (name shape draw))
;; runs, wrap, direction, indent: what it was made from (wrap is the width it was given to wrap at, or #f). ink: the
;; rgba all its runs share, or #f.
(struct text-layout (text lines rtl? width height shaper handle runs wrap direction indent ink))

;; What the arrow keys follow in text of both directions: the drawn order, as on macOS and GNOME, or the reading
;; order, as on Windows.
(define current-caret-order (make-parameter (if (eq? (system-type) 'windows) 'logical 'visual)))

(define (lay-out-text shaper runs #:width [width #f] #:direction [direction 'auto] #:indent [indent 0])
  (define text (string-append* (map styled-run-text runs)))
  (define ink (shared-ink runs))
  (define-values (rtl? lines handle) ((text-shaper-shape shaper) runs width direction indent (and ink #t)))
  (define cut (for/list ([ln (in-list lines)])
                (define clusters (delay (by-grapheme text ln)))
                (cut-line (layout-line-from ln) (layout-line-to ln) (layout-line-x ln) (layout-line-top ln) (layout-line-width ln)
                          (layout-line-height ln) (layout-line-baseline ln) clusters
                          (delay (let ([cs (force clusters)])
                                   (for/and ([c (in-vector cs)] [next (in-vector cs 1)]) (<= (cluster-to c) (cluster-from next))))))))
  (text-layout text cut rtl?
               (for/fold ([w 0]) ([ln (in-list cut)]) (max w (+ (layout-line-x ln) (layout-line-width ln))))
               (for/fold ([h 0]) ([ln (in-list cut)]) (max h (+ (layout-line-top ln) (layout-line-height ln))))
               shaper handle runs width direction indent ink))
;; The rgba all runs are drawn in, or #f when they differ.
(define (shared-ink runs)
  (define first-ink (styled-run-ink (car runs)))
  (and (for/and ([r (in-list (cdr runs))]) (or (eq? (styled-run-ink r) first-ink) (equal? (color->hex (styled-run-ink r)) (color->hex first-ink))))
       (parse-color first-ink)))
;; l, whose runs share one ink, in another: nothing is laid out again.
(define (text-layout-in-ink l ink)
  (struct-copy text-layout l [ink (parse-color ink)]
               [runs (for/list ([r (in-list (text-layout-runs l))])
                       (if (box-run? r)
                           (make-box-run (styled-run-font r) ink (box-run-width r) (box-run-ascent r) (box-run-descent r))
                           (struct-copy styled-run r [ink ink])))]))

;; Under a recording surface (a display list), one operation of its own: the shaper draws past the surface's
;; calls, so there is nothing else to record.
;; What a layout says of itself in a display list, as data: all it was made from, so two that draw alike compare equal.
(define (made-from l)
  (list (for/list ([r (in-list (text-layout-runs l))])
          (append (list (styled-run-text r) (styled-run-font r) (styled-run-ink r))
                  (if (styled-run-underline? r) '(underline) '())
                  (if (box-run? r) (list (box-run-width r) (box-run-ascent r) (box-run-descent r)) '())))
        (text-layout-wrap l) (text-layout-direction l) (text-layout-indent l)))
(define (draw-text-layout! g l x y)
  (draw-or-record! g (list 'text-layout (made-from l) x y)
                   (lambda (g) ((text-shaper-draw (text-layout-shaper l)) g (text-layout-handle l) #f x y (text-layout-ink l)))))
;; A shaper draws a line from the left end of its baseline. Recorded as an operation of its own, as a whole layout is.
(define (draw-text-layout-line! g l i x y)
  (define ln (list-ref (text-layout-lines l) i))
  (draw-or-record! g (list 'text-layout-line (made-from l) i x y)
                   (lambda (g)
                     ((text-shaper-draw (text-layout-shaper l)) g (text-layout-handle l) i
                      (+ x (layout-line-x ln)) (+ y (- (layout-line-baseline ln) (layout-line-top ln))) (text-layout-ink l)))))

;; A shaper's clusters follow the font: a ligature (ffi) is one cluster of three characters, and an accent the font
;; has no joined glyph for is a cluster of its own. The caret follows the reader, so a ligature is shared out among
;; its characters and an accent joins its letter.
(define (by-grapheme text ln)
  (define raw (join-empty text (sort (vector->list (layout-line-clusters ln)) < #:key cluster-from)))
  (define end (layout-line-to ln))
  (define (starts-in from to)
    (let loop ([p (let ([f (grapheme-floor text from)]) (if (< f from) (grapheme-next text from) f))])
      (if (< p to) (cons p (loop (grapheme-next text p))) '())))
  ;; no character below U+0300 joins the one before it, but for a line feed, which a paragraph has none of
  (define (apart? p) (or (= p (string-length text)) (char<? (string-ref text p) #\u0300)))
  ;; c shared out among the characters that start in it, or joined to the last one when none does
  (define (share-out c starts out)
    (define k (length starts))
    (define x (cluster-x c)) (define w (cluster-w c)) (define rtl? (cluster-rtl? c))
    (cond
      [(pair? starts)
       (define share (/ w k))
       (for/fold ([out out]) ([p (in-list starts)] [i (in-naturals)])
         (cons (cluster p (min end (grapheme-next text p)) (+ x (* share (if rtl? (- k 1 i) i))) share rtl?) out))]
      [(pair? out)
       (define before (car out))
       (define left (min x (cluster-x before)))
       (define right (max (+ x w) (+ (cluster-x before) (cluster-w before))))
       ;; A joiner before a tab takes the paragraph's direction, so it may be drawn far from its letter, with other
       ;; text between them; the letter keeps its own place then.
       (if (<= (- right left) (+ w (cluster-w before) 0.01))
           (cons (struct-copy cluster before [x left] [w (- right left)]) (cdr out))
           out)]
      [else (list (struct-copy cluster c [to (max (cluster-to c) (min end (grapheme-next text (cluster-from c))))]))]))
  (define pieces
    (for/fold ([out '()]) ([c (in-list raw)])
      (if (and (= (cluster-to c) (add1 (cluster-from c))) (apart? (cluster-from c)) (apart? (cluster-to c)))
          (cons c out)
          (share-out c (starts-in (cluster-from c) (cluster-to c)) out))))
  (list->vector (sort (reverse pieces) drawn-before?)))

;; Is a drawn to the left of b? A cluster of no width, such as the space a wrapped line ends in, starts where the
;; next one does and is left of it; two of them are in their direction's order.
(define (drawn-before? a b)
  (define xa (cluster-x a)) (define xb (cluster-x b))
  (define empty-a? (zero? (cluster-w a))) (define empty-b? (zero? (cluster-w b)))
  (cond [(not (= xa xb)) (< xa xb)]
        [(not (eq? empty-a? empty-b?)) empty-a?]
        [else (if (cluster-rtl? a) (> (cluster-from a) (cluster-from b)) (< (cluster-from a) (cluster-from b)))]))

;; Some fonts draw a joined pair (Arabic lam and alef) as one glyph and give the second letter a cluster of no width.
;; The two are one cluster then, shared out as a ligature is, or two caret stops would be in one place.
(define (join-empty text cs)
  (for/fold ([out '()] #:result (reverse out)) ([c (in-list cs)])
    (if (and (pair? out) (zero? (cluster-w c)) (eq? (cluster-rtl? c) (cluster-rtl? (car out)))
             (char-alphabetic? (string-ref text (cluster-from c))))
        (cons (struct-copy cluster (car out) [to (cluster-to c)]) (cdr out))
        (cons c out))))

;; ---- the caret ------------------------------------------------------------------------------------

;; The line a position is on, as (values line index).
(define (line-of l pos affinity)
  (define lines (text-layout-lines l))
  (define i (or (for/last ([ln (in-list lines)] [i (in-naturals)]
                           #:when (if (eq? affinity 'after) (<= (layout-line-from ln) pos) (or (= i 0) (< (layout-line-from ln) pos))))
                  i)
                0))
  (values (list-ref lines i) i))

;; Where the caret stands for a position, as (values position line index): not inside a character, but for one that a
;; line starts or ends in (a line may wrap between a space and an accent), which that line's edge is a place in.
(define (stop-at l pos affinity)
  (define-values (ln i) (line-of l pos affinity))
  (values (if (or (= pos (layout-line-from ln)) (= pos (layout-line-to ln)))
              pos
              (max (layout-line-from ln) (grapheme-floor (text-layout-text l) pos)))
          ln i))

;; The place of a position on its line: how many clusters are drawn to its left.
(define (place-on ln pos affinity)
  (define cs (layout-line-clusters ln))
  (define (find-by accessor) (for/first ([c (in-vector cs)] [i (in-naturals)] #:when (= (accessor c) pos)) i))
  (define (at-start) (let ([i (find-by cluster-from)]) (and i (if (cluster-rtl? (vector-ref cs i)) (add1 i) i))))
  (define (at-end) (let ([i (find-by cluster-to)]) (and i (if (cluster-rtl? (vector-ref cs i)) i (add1 i)))))
  (or (if (eq? affinity 'after) (or (at-start) (at-end)) (or (at-end) (at-start))) 0))

(define (place-x ln place)
  (define cs (layout-line-clusters ln))
  (define n (vector-length cs))
  (cond [(= n 0) (layout-line-x ln)]
        [(< place n) (cluster-x (vector-ref cs place))]
        [else (define c (vector-ref cs (sub1 n))) (+ (cluster-x c) (cluster-w c))]))

(define (text-layout-caret l pos [affinity 'after])
  (define-values (p ln _i) (stop-at l pos affinity))
  (rect (place-x ln (place-on ln p affinity)) (layout-line-top ln) 0 (layout-line-height ln)))

;; The position at one side of a cluster, held to that cluster.
(define (side-of c side)
  (if (eq? (cluster-rtl? c) (eq? side 'left))
      (values (cluster-to c) 'before)
      (values (cluster-from c) 'after)))

(define (text-layout-hit l x y)
  (define lines (text-layout-lines l))
  (define ln (or (for/first ([ln (in-list lines)] #:when (< y (+ (layout-line-top ln) (layout-line-height ln)))) ln) (last lines)))
  (define cs (layout-line-clusters ln))
  (define n (vector-length cs))
  (cond
    [(= n 0) (values (layout-line-from ln) 'after)]
    [else
     (define c (or (for/first ([c (in-vector cs)] #:when (< x (+ (cluster-x c) (cluster-w c)))) c) (vector-ref cs (sub1 n))))
     (side-of c (if (< x (+ (cluster-x c) (/ (cluster-w c) 2))) 'left 'right))]))

;; The line's clusters, from the left, but for those at its start that end at from or before. In a line whose clusters
;; are in the text's order they are found by halving: a row with many styles asks once for each.
(define (clusters-from ln from)
  (define cs (layout-line-clusters ln))
  (in-vector cs (if (force (cut-line-in-order?* ln))
                    (let loop ([low 0] [high (vector-length cs)])
                      (define middle (quotient (+ low high) 2))
                      (cond [(= low high) low]
                            [(> (cluster-to (vector-ref cs middle)) from) (loop low middle)]
                            [else (loop (add1 middle) high)]))
                    0)))
(define (text-layout-selection l from0 to0)
  (define from (min from0 to0)) (define to (max from0 to0))
  (append*
   (for/list ([ln (in-list (text-layout-lines l))])
     (define spans   ; from left to right, neighbours joined, the last one first
       (for/fold ([out '()]) ([c (clusters-from ln from)]
                              #:break (and (force (cut-line-in-order?* ln)) (>= (cluster-from c) to))
                              #:when (and (< (cluster-from c) to) (> (cluster-to c) from)))
         (define a (cluster-x c)) (define b (+ a (cluster-w c)))
         (if (and (pair? out) (<= (- a (cdar out)) 0.01))
             (cons (cons (caar out) b) (cdr out))
             (cons (cons a b) out))))
     (for/list ([s (in-list (reverse spans))])
       (rect (car s) (layout-line-top ln) (- (cdr s) (car s)) (layout-line-height ln))))))

;; One step over the character drawn beside the caret. The caret then belongs to the character it stepped over, so
;; the next step goes on the same way even where two directions meet. Past the end of a wrapped line it goes on at
;; the next line in reading order; at the paragraph's end it stays.
(define (text-layout-move l pos affinity direction)
  (text-layout-step l pos affinity direction (lambda (q side) #t)))

;; The first of the steps that way whose place is good, or where it was when none is. The steps are counted by what is
;; drawn, not from place to place, so they end: two drawn places may be one position.
(define (text-layout-step l pos affinity direction good?)
  (define lines (text-layout-lines l))
  (define-values (p ln i) (stop-at l pos affinity))
  (define right? (eq? direction 'right))
  (define line-step (if (eq? right? (text-layout-rtl? l)) -1 1))
  (define (first-place ln) (if right? 0 (vector-length (layout-line-clusters ln))))
  ;; Going on at the end of a wrapped line, the caret is drawn at the start of the next one, the same position. Only
  ;; when that is the next line's edge: a line that starts with a run of the other direction starts inside itself.
  (define (place-of c)
    (define-values (q side) (side-of c direction))
    (define after-line (and (eq? side 'before) (= line-step 1)
                            (for/first ([o (in-list (cdr lines))] #:when (= (layout-line-from o) q)) o)))
    (values q (if (and after-line (= (place-on after-line q 'after) (first-place after-line))) 'after side)))
  (let loop ([ln ln] [i i] [place (place-on ln p affinity)])
    (define cs (layout-line-clusters ln))
    (define k (if right? place (sub1 place)))
    (define next-i (+ i line-step))
    (cond
      [(and (<= 0 k) (< k (vector-length cs)))
       (define-values (q side) (place-of (vector-ref cs k)))
       (if (good? q side) (values q side) (loop ln i (if right? (add1 k) k)))]
      [(and (<= 0 next-i) (< next-i (length lines)))
       (define next (list-ref lines next-i))
       (loop next next-i (first-place next))]
      [else (values p affinity)])))
