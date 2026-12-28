#lang racket/base
;; A long text laid out in rows, as much of it as is asked for (layer 2; docs/DESIGN.md section 11, C2, #123 and
;; #148). Pure: a text-flow is an immutable value made of a text, its decorations and how to show them, and every
;; question about places on the screen is a function of it. A text view asks; nothing here knows an element.
;;
;;   (make-text-flow text #:theme #:font #:ink #:width #:sources #:spacing #:cache)
;;                                   #:view-size says how large an element shown in the text is: (inline-view -> w h)
;;   (flow-row-at f pos affinity)    the row that shows a position
;;   (flow-row-after f row)  (flow-row-before f row)      its neighbours, or #f
;;   (flow-caret-x f row pos affinity)  (flow-hit f row x)  (flow-spans f row from to)
;;   (flow-row-height row)           all a row takes, from its top to the next one's. The first row of a line has the line's space
;;                                   above in it, (flow-row-space-before row), and the last the space below: what is between is
;;                                   (flow-row-line-height row), where the letters, the caret and a selection are
;;   (flow-move f pos affinity dir)  a step 'left or 'right as drawn; (flow-step f pos dir) 'back or 'forward as read
;;
;;
;; Rows and lines. Rows stand one below another: scrolling and the scroll bar go by them. A line of letters is where the
;; caret, a click, a selection and what is drawn are. In a text without tables a row is a line (flow-line?), and what
;; takes a row above takes a line. A table's row (#363) holds the lines of its cells, each at a place of its own:
;;   (flow-place-at f pos affinity)  the line that shows a position, the row it is in, and x and y from that row's left and top
;;   (flow-row-places f row)         all the lines that show in a row
;;   (flow-place-in f row x y)       the one nearest a point of the row; (flow-place-beside f place x 'up) the one above it at x
;;   (flow-x-at f pos affinity)     where the caret at a position is across, from its row's left
;;   (flow-row-cells row)            a table's row's cells, each with its part of the row
;;   (flow-stop f pos dir)           pos, or from a place where no caret can stand the next one that way: the empty lines that
;;                                   end a row and a table, and the cells that a merged one covers
;;
;; A line of the text is laid out in pieces of about piece-size characters. Each piece starts where a row starts, so
;; wrapping comes out as it would for the whole line, and typing in a long paragraph lays out one piece again, not the
;; paragraph. A line longer than cut-size is cut there, as if it ended, so nothing walks a line of megabytes.
;;
;; What a row shows is not always what the text holds: a fold hides some, an inlay hint adds some. A piece keeps
;; segments that say which characters shown stand for which in the text:
;;   'text      shown as they are, one for one
;;   'hidden    in the text, not shown
;;   'replaced  shown as something else, and passed by the caret in one step
;;   'virtual   shown, not in the text
(require "../drawing/font.rkt" "../base/contract.rkt" racket/list racket/match racket/math racket/string
         "../drawing/color.rkt" "../base/geom.rkt" "../drawing/gfx.rkt" "../base/text-lib.rkt" "../drawing/text-layout.rkt" "../drawing/text-style.rkt" "../tree/text-decoration.rkt" "../drawing/theme.rkt" "../base/rich-text.rkt" "text-geometry.rkt" racket/lazy-require)
(lazy-require ["tab-stops.rkt" (tabs-set)])      ; few texts have any
(module compiled-too racket/base (require (for-label (only-in "tab-stops.rkt"))))      ; by `raco make` (#506)
(define position/c exact-nonnegative-integer?)
(provide
 (contract-out
  [make-text-flow (->* (rope? #:theme theme? #:font font? #:ink color/c)
                       (#:width (or/c #f (>=/c 0)) #:sources (listof decoration-source/c) #:spacing (>=/c 1) #:cache flow-cache?
                        #:view-size (-> inline-view? (values (>=/c 0) (>=/c 0))) #:properties property-set? #:zoom (>/c 0))
                       text-flow?)]
  [text-flow? (-> any/c boolean?)]
  [text-flow-text (-> text-flow? rope?)]
  [make-flow-cache (-> flow-cache?)]
  [flow-cache? (-> any/c boolean?)]
  [flow-row? (-> any/c boolean?)]
  [flow-line? (-> any/c boolean?)]
  [flow-row-index (-> flow-row? position/c)]
  [flow-row-start (-> flow-row? position/c)]
  [flow-row-end (-> flow-row? position/c)]
  [flow-row-height (-> flow-row? (>=/c 0))]
  [flow-row-space-before (-> flow-line? (>=/c 0))]
  [flow-row-space-after (-> flow-line? (>=/c 0))]
  [flow-row-line-height (-> flow-line? (>=/c 0))]
  [flow-row-room-above (-> flow-line? (>=/c 0))]
  [flow-row-box-below (-> flow-line? (>=/c 0))]
  [flow-row-prefix (-> flow-line? (or/c #f string?))]
  [flow-row-prefix-bounds (-> text-flow? flow-line? rect?)]
  [flow-row-first? (-> flow-line? boolean?)]
  [flow-row-last? (-> flow-line? boolean?)]
  [flow-row-baseline (-> flow-line? real?)]
  [flow-row-rtl? (-> flow-line? boolean?)]
  [flow-row-look (-> flow-line? row-look?)]
  [flow-row-shown (-> flow-line? (listof flow-shown?))]
  [struct flow-shown ([content (or/c string? inline-image? inline-view?)] [from position/c] [to position/c] [bounds rect?])]
  [struct row-look ([style text-style?] [gutter (listof gutter-mark?)])]
  [flow-row-at (->* (text-flow? position/c) (affinity/c) flow-row?)]
  [flow-top-row (-> text-flow? exact-nonnegative-integer? flow-row?)]
  [flow-row-after (-> text-flow? flow-row? (or/c #f flow-row?))]
  [flow-row-before (-> text-flow? flow-row? (or/c #f flow-row?))]
  [flow-row-width (-> flow-line? (>=/c 0))]
  [flow-row-left (-> flow-line? real?)]
  [flow-caret-x (->* (text-flow? flow-line? position/c) (affinity/c) real?)]
  [flow-hit (-> text-flow? flow-line? real? (values position/c affinity/c))]
  [flow-spans (-> text-flow? flow-line? position/c position/c (listof (cons/c real? (>=/c 0))))]
  [flow-move (-> text-flow? position/c affinity/c (or/c 'left 'right) (values position/c affinity/c))]
  [flow-step (-> text-flow? position/c (or/c 'back 'forward) position/c)]
  [flow-hidden-range (-> text-flow? position/c position/c (or/c #f (cons/c position/c position/c)))]
  ;; lines in rows, and tables
  [flow-place? (-> any/c boolean?)]
  [flow-place-row (-> flow-place? flow-row?)]
  [flow-place-line (-> flow-place? flow-line?)]
  [flow-place-x (-> flow-place? real?)]
  [flow-place-y (-> flow-place? real?)]
  [flow-place-cell (-> flow-place? (or/c #f text-table-cell?))]
  [flow-row-places (-> text-flow? flow-row? (listof flow-place?))]
  [flow-place-at (->* (text-flow? position/c) (affinity/c) flow-place?)]
  [flow-place-in (-> text-flow? flow-row? real? real? flow-place?)]
  [flow-x-at (->* (text-flow? position/c) (affinity/c) real?)]
  [flow-place-beside (-> text-flow? flow-place? real? (or/c 'up 'down) (or/c #f flow-place?))]
  [flow-table-at (-> text-flow? position/c (or/c #f text-table?))]
  [flow-row-table (-> flow-row? (or/c #f text-table?))]
  [flow-row-right (-> flow-row? real?)]
  [struct flow-cell ([cell text-table-cell?] [bounds rect?])]
  [flow-row-cells (-> flow-row? (listof flow-cell?))]
  [flow-cell-range (-> text-flow? position/c (or/c #f (cons/c position/c position/c)))]
  [flow-stop (-> text-flow? position/c (or/c 'back 'forward) position/c)]
  [draw-flow-cells! (->* (gfx? text-flow? flow-row? real? real? #:line (or/c #f color/c)) (#:over (-> text-table-cell? rect? any)) void?)]
  [flow-style-font (-> text-flow? (or/c #f symbol? text-style?) font?)]
  [flow-style-ink (-> text-flow? (or/c #f symbol? text-style?) color/c)]
  [flow-color (-> text-flow? (or/c symbol? color/c) color/c)]
  [flow-row-boxed? (-> flow-line? boolean?)]
  [draw-flow-box! (-> gfx? text-flow? flow-line? real? real? void?)]
  [draw-flow-row! (->* (gfx? text-flow? flow-line? real? real?) (#:under (-> any)) void?)]
;; blocks, for what keeps their heights (flow-heights.rkt)
  [struct flow-block ([start position/c] [end position/c] [rows exact-positive-integer?] [height (>=/c 0)] [joined? boolean?]
                      [shape (or/c #f flow-shape?)] [sized (listof (cons/c inline-view? size?))] [boxed? boolean?])]
  [flow-block-at (-> text-flow? position/c flow-block?)]
  [flow-block-after (-> text-flow? flow-block? (or/c #f flow-block?))]
  [flow-row-in-block (-> text-flow? flow-row? (values position/c (>=/c 0)))]
  [flow-block-row (-> text-flow? position/c (>=/c 0) (values flow-row? (>=/c 0)))]
  [struct flow-table-row ([start position/c] [end position/c] [shape flow-shape?])]
  [struct flow-shape ([columns (vectorof real?)] [last? boolean?] [above? boolean?] [below? boolean?])]
  [flow-table-row-at (-> text-flow? position/c (or/c #f flow-table-row?))]
  [flow-afresh (-> text-flow? text-flow?)]
  [flow-measures-as? (-> text-flow? text-flow? boolean?)]
  [flow-view-size (-> text-flow? inline-view? size?)]
  [flow-guess (-> text-flow? position/c position/c (>=/c 0))]
  [text-flow-theme (-> text-flow? theme?)]
  [text-flow-sources (-> text-flow? (listof decoration-source/c))]
  [text-flow-properties (-> text-flow? property-set?)]
  [draw-flow-text! (-> gfx? text-flow? string? (or/c #f symbol? text-style?) real? real? #:right? boolean? void?)]))


(define piece-size 1000)
(define cut-size 10000)

;; runs memoises what one flow has worked out: a start -> its piece, a range -> its decorations,
;; a source's index -> what it was asked and answered. line: a box of the line last asked about, as (cons start end), or #f.
;; properties: those of a rich text, whose tables are laid out as such; tables: a box of a table-layout for each that was
;; asked about. zoom: what the widths of a table's columns are multiplied by. range: in the flow of a table's cell, which is a flow over the same text, the cell's text as (cons from to);
;; unlettered: the way a paragraph with no letters reads.
;; #f in a flow of all of the text.
(struct text-flow (text theme font ink width sources spacing cache view-size pieces ranges line base properties tables range zoom unlettered)
  ;; what the editing commands ask (text-geometry.rkt)
  #:property prop:text-geometry
  (geometry-methods
   (lambda (f) (text-flow-text f))
   (lambda (f pos affinity) (flow-row-rtl? (flow-place-line (flow-place-at f pos affinity))))
   (lambda (f pos affinity) (flow-x-at f pos affinity))
   (lambda (f pos affinity dir) (flow-move f pos affinity dir))
   (lambda (f pos dir) (flow-step f pos dir))
   (lambda (f pos affinity x n) (rows-on f pos affinity x n))
   (lambda (f pos affinity) (let ([line (flow-place-line (flow-place-at f pos affinity))]) (values (flow-row-start line) (flow-row-end line))))
   (lambda (f pos) (flow-stop f pos 'forward))
   (lambda (f from to) (flow-hidden-range f from to))
   (lambda (f pos) (flow-table-at f pos))
   (lambda (f pos) (flow-cell-range f pos))))
(define (low-of f) (if (text-flow-range f) (car (text-flow-range f)) 0))
(define (high-of f) (if (text-flow-range f) (cdr (text-flow-range f)) (rope-length (text-flow-text f))))
;; Layouts by what was laid out, kept from one flow to the next: an edit makes a new flow, and nearly every piece of
;; it is laid out already. Two generations, so what was not used lately goes.
;; reading: a box with the rich text whose tables were read last, and those tables (read-again), or #f.
(struct flow-cache ([young #:mutable] [old #:mutable] reading))
(define (make-flow-cache [reading (box #f)]) (flow-cache (make-hash) (make-hash) reading))
(define cache-size 400)
(define (cache-ref! c key make)
  (define young (flow-cache-young c))
  (or (hash-ref young key #f)
      (let ([v (or (hash-ref (flow-cache-old c) key #f) (make))])
        (when (>= (hash-count young) cache-size)
          (set-flow-cache-old! c young)
          (set-flow-cache-young! c (make-hash)))
        (hash-set! (flow-cache-young c) key v)
        v)))

(define (make-text-flow text #:theme theme #:font font #:ink ink #:width [width #f] #:sources [sources '()]
                        #:spacing [spacing 1.25] #:cache [cache (make-flow-cache)]
                        #:view-size [view-size (lambda (v) (values 16 16))] #:properties [properties empty-property-set]
                        #:zoom [zoom 1])
  (define plain (car (text-layout-lines (cache-ref! cache (list 'plain font)
                                                    (lambda () (lay-out-text (list (styled-run "Xg" font "black"))))))))
  (text-flow text theme font ink width sources spacing cache view-size (make-hasheqv) (make-hash) (box #f) plain
             properties (box '()) #f zoom 'ltr))

;; ---- styles ---------------------------------------------------------------------------------------

(define (style-of f s) (cond [(not s) plain-text-style] [(symbol? s) (theme-text-style (text-flow-theme f) s)] [else s]))
(define (flow-color f c) (parse-color (if (symbol? c) (theme-color (text-flow-theme f) c) c)))
(define (font-of f st) (text-style-font (text-flow-font f) st))
(define (ink-of f st) (let ([c (text-style-color st)]) (if c (flow-color f c) (text-flow-ink f))))
(define (flow-style-font f s) (font-of f (style-of f s)))
(define (flow-style-ink f s) (ink-of f (style-of f s)))

;; ---- decorations ----------------------------------------------------------------------------------

;; Every source's decorations that meet [from, to], in the sources' order.
(define (decorations-of f from to)
  ;; a set made for a longer text, whose owner has not caught up with an edit, may reach past this one's end
  (define (inside? d) (<= (decoration-to d) (rope-length (text-flow-text f))))
  (hash-ref! (text-flow-ranges f) (cons from to)
             (lambda ()
               (append* (for/list ([s (in-list (text-flow-sources f))] [i (in-naturals)])
                          (if (decoration-set? s) (filter inside? (decorations-in s from to)) (answer-of f s i from to)))))))
;; What source i, a procedure, says of [from, to]. A flow asks about many small ranges close to one another, and an
;; answer may cost the reading of a whole line, so a source is asked about blocks of block-size characters, once
;; each, and a range inside one that was asked about is answered from that.
(define block-size 1024)
(define (answer-of f s i from to)
  (define asked (hash-ref (text-flow-ranges f) i '()))
  (define known (findf (lambda (a) (<= (vector-ref a 0) from to (vector-ref a 1))) asked))
  (define answer
    (or known
        (let* ([a (* block-size (quotient from block-size))]
               [b (min (rope-length (text-flow-text f)) (* block-size (add1 (quotient to block-size))))]
               [new (vector a b (s (text-flow-text f) a b))])
          (hash-set! (text-flow-ranges f) i (cons new asked))
          new)))
  (for/list ([d (in-list (vector-ref answer 2))] #:when (and (<= (decoration-from d) to) (>= (decoration-to d) from))) d))

;; The ranges not shown as they are that meet [from, to]: a sorted list of disjoint (vector from to spec). Where two
;; overlap, the one that starts first is shown, the longer of two that start together, and the rest of the other is
;; hidden: a fold over a link is a fold.
(define (units-in f from to) (cut-units f (whole-units f from to)))
(define (whole-units f from to)
  (define ds (for/list ([d (in-list (decorations-of f from to))]
                        #:when (and (eq? (decoration-kind d) 'replace) (< (decoration-from d) (decoration-to d))))
               d))
  (define sorted (sort ds (lambda (a b) (or (< (decoration-from a) (decoration-from b))
                                            (and (= (decoration-from a) (decoration-from b)) (> (decoration-to a) (decoration-to b)))))))
  (reverse
   (for/fold ([out '()]) ([d (in-list sorted)])
     (define a (decoration-from d)) (define b (decoration-to d))
     (define end (if (pair? out) (vector-ref (car out) 1) 0))
     (cond [(and (pair? out) (<= b end)) out]
           [else (cons (vector (max a end) b (and (>= a end) (decoration-spec d))) out)]))))

;; A table's rows and cells stay what they are: of a fold that has a part of a table, that part shows, with the line break
;; before the table, and in a cell the fold goes no further than the cell. One that has all of a table hides it.
(define (cut-units f units)
  (cond
    [(null? units) '()]
    [(text-flow-range f)
     => (lambda (range)
          (for*/list ([u (in-list units)] [a (in-value (max (car range) (vector-ref u 0)))] [b (in-value (min (cdr range) (vector-ref u 1)))] #:when (< a b))
            (vector a b (and (= a (vector-ref u 0)) (vector-ref u 2)))))]
    [(no-tables? f) units]
    [else
     (for*/list ([u (in-list units)]
                 [first-in (in-value (table-at f (vector-ref u 0)))]
                 [last-in (in-value (or (table-at f (sub1 (vector-ref u 1)))
                                        (let ([next (table-at f (vector-ref u 1))]) (and next (= (table-from next) (vector-ref u 1)) next))))]
                 [a (in-value (if (and first-in (not (hides? u first-in))) (table-to first-in) (vector-ref u 0)))]
                 [b (in-value (if (and last-in (not (hides? u last-in))) (sub1 (table-from last-in)) (vector-ref u 1)))]
                 #:when (< a b))
       (vector a b (and (= a (vector-ref u 0)) (vector-ref u 2))))]))

;; The unit that holds the character at pos, or #f.
(define (unit-over f pos)
  (for/first ([u (in-list (units-in f pos (min (add1 pos) (rope-length (text-flow-text f)))))]
              #:when (and (<= (vector-ref u 0) pos) (< pos (vector-ref u 1))))
    u))
;; The unit that hides a line break in [from, to), as (cons from to): the fold that keeps two lines on one row.
(define (flow-hidden-range f0 from to)
  (define f (flow-for f0 from))
  (for/first ([u (in-list (units-in f from to))] #:when (and (< (vector-ref u 0) to) (> (vector-ref u 1) from)))
    (cons (vector-ref u 0) (vector-ref u 1))))

;; ---- pieces ---------------------------------------------------------------------------------------

;; What rows come from: a piece of a line, or a table. rows: a vector of them.
(struct block (start end next joined? rows))
;; segs: what is shown, in the text's order. next: the next piece's start, or #f at the end of the text.
;; joined?: the next piece goes on in the same line. shift: where the text's left edge is, before its rows are aligned.
;; prefix-x: where a prefix starts, or for a line that reads from the right (and wraps, so that it has a right edge) ends.
;; prefix-style: of a prefix that is a string. tabs: those that something fills the way of to their stop, each (vector at leader style), at a place
;; in the shown string.
;; box: the paragraph's borders and background (frame), or #f
(struct piece block (first? layout segs paints look shift prefix wrap-prefix prefix-x spots prefix-style tabs box))
;; left, right: its sides, from where rows without an indent start; right is #f when there is no width. lines: (list top right bottom left), each #f or
;; (cons width ink). ground: a colour or #f. above?, below?: the paragraph before, or after, is in the same box
(struct frame (left right lines ground above? below?))
(define (frame-pad f) (* 4 (text-flow-zoom f)))      ; between a border, or the edge of a background, and the letters
;; content shown that is not in the text, for [from, to] of it: its characters [at, end) in the shown string, and for an
;; image or an element (box?) its size, from its baseline up and down
(struct spot (content from to at end box? width ascent height) #:transparent)
(struct seg (kind from to shown-from shown-to) #:transparent)
;; what is painted with a run and is not its glyphs: a background, a line under it or through it
(struct paint (from to style ink) #:transparent)
;; height: all of it, with the space before and after the line in it. above: from its top to that of its letters' line.
;; aligned: how far its line's alignment moves it, to the left when negative
(struct flow-row (piece index start end) #:transparent)
;; pad-above, pad-below: what of the space before and after is the box's, inside it
(struct text-row flow-row (line full-height above aligned space-before space-after pad-above pad-below) #:transparent)
;; known-height: #f until it is asked for, which lays out the cells of the row
(struct table-row flow-row (layout [known-height #:mutable]))
(define (flow-row-height r) (if (text-row? r) (text-row-full-height r) (row-height (table-row-layout r) (flow-row-index r))))
(define flow-line? text-row?)
(define flow-row-space-before text-row-space-before)
(define flow-row-space-after text-row-space-after)
;; What of the space before is above the paragraph's box, and how far below its letters' line the box ends
(define (flow-row-room-above r) (- (flow-row-space-before r) (text-row-pad-above r)))
(define flow-row-box-below text-row-pad-below)
(define (flow-row-line-height r) (- (flow-row-height r) (flow-row-space-before r) (flow-row-space-after r)))
;; where the layout's left edge is for this row: whatever turns a place of the layout into one of the row adds it
(define (row-shift r) (+ (piece-shift (flow-row-piece r)) (text-row-aligned r)))
(struct row-look (style gutter) #:transparent)
(define no-look (row-look plain-text-style '()))
(define (flow-row-first? r) (and (piece-first? (flow-row-piece r)) (= 0 (flow-row-index r))))
(define (flow-row-last? r)
  (define p (flow-row-piece r))
  (and (not (block-joined? p)) (= (flow-row-index r) (sub1 (vector-length (block-rows p))))))
;; how far below the row's top its letters stand
(define (flow-row-baseline r)
  (define ln (text-row-line r))
  (+ (text-row-above r) (- (layout-line-baseline ln) (layout-line-top ln))))
(define (flow-row-rtl? r) (text-layout-rtl? (piece-layout (flow-row-piece r))))
(define (flow-row-look r) (piece-look (flow-row-piece r)))

;; The line pos is on, as (cons start end). Laying a line out asks for it many times over, and finding it reads a chunk
;; of the text, so the last one is kept.
(define (line-of f pos)
  (define last (unbox (text-flow-line f)))
  (cond
    [(and last (<= (car last) pos (cdr last))) last]
    [else
     (define t (text-flow-text f))
     (define n (rope-offset->line t pos))
     (define found (cons (max (low-of f) (rope-line->offset t n)) (min (high-of f) (rope-line-end t n))))
     (set-box! (text-flow-line f) found)
     found]))
(define (line-start-of f pos) (car (line-of f pos)))
(define (line-end-of f pos) (cdr (line-of f pos)))
;; The start of the line after the break at end, a line's end; #f when no break is there: a cut, or the text's end.
(define (after-break t end)
  (define s (rope-ref-string t end (min (rope-length t) (+ end 2))))
  (cond [(regexp-match? #rx"^\n" s) (add1 end)] [(string=? s "\r\n") (+ end 2)] [else #f]))

;; The cuts of an overlong line: every cut-size characters from its start, moved off the middle of a character.
(define (cut-at t line-start k)
  (define p (+ line-start (* k cut-size)))
  (define from (- p 32))
  (+ from (grapheme-floor (rope-ref-string t from (min (rope-length t) (+ p 32))) 32)))
(define (next-cut f pos)
  (define t (text-flow-text f))
  (define ls (line-start-of f pos)) (define le (line-end-of f pos))
  (let loop ([k (add1 (quotient (- pos ls) cut-size))])
    (and (< (+ ls (* k cut-size)) le)
         (let ([c (cut-at t ls k)]) (if (> c pos) c (loop (add1 k)))))))
(define (last-cut f pos)
  (define t (text-flow-text f))
  (define ls (line-start-of f pos))
  (let loop ([k (quotient (- pos ls) cut-size)])
    (if (= k 0) ls (let ([c (cut-at t ls k)]) (if (<= c pos) c (loop (sub1 k)))))))

;; Where the pieces that lead to pos start: the start of its line, or of the line a fold that hides that line's break
;; begins on, or the last cut before pos.
(define (walk-start f pos)
  (define t (text-flow-text f))
  (define table (table-over f pos))
  (define s (if table (table-from table) (last-cut f pos)))
  (define u (and (not table) (> s (low-of f)) (unit-over f (sub1 s))))
  (cond [(and u (> (vector-ref u 1) s)) (walk-start f (vector-ref u 0))]
        [(and u (char=? (rope-char-ref t (sub1 s)) #\newline)) (walk-start f (vector-ref u 0))]
        [else s]))

(define (piece-at f start)
  (hash-ref! (text-flow-pieces f) start
             (lambda () (let ([table (table-over f start)]) (if table (table-layout-block table) (make-piece f start))))))

(define (make-piece f start)
  (define t (text-flow-text f))
  ;; how far it reaches: the line's end, or a fold's line's end, a cut, or piece-size characters
  (define-values (end complete?)
    ;; least: the end of a fold it must reach, which may be inside a character or a Windows line break
    (let loop ([least start] [enough (+ start piece-size)])
      (define line (max least (line-end-of f least)))
      (define cut (next-cut f start))
      (define stop (if cut (min cut line) line))
      (define e (max least (if (< enough stop) (grapheme-end t enough) stop)))
      (define over (for/last ([u (in-list (units-in f start (min (add1 e) (rope-length t))))]   ; one may start at the line break
                              #:when (and (<= (vector-ref u 0) e) (> (vector-ref u 1) e) (or (< (vector-ref u 0) e) (= e line))))
                     (vector-ref u 1)))
      (cond [over (loop over (max over enough))]
            [else (values e (>= e stop))])))
  (define first? (or (= start 0) (= start (line-start-of f start))))
  (define decorations (decorations-of f start end))
  ;; what is said of the line at its start holds for every piece of it
  (define line-start (line-start-of f start))
  (define (looks-of ds from to)
    (for/list ([d (in-list ds)]
               #:when (and (eq? (decoration-kind d) 'line) (line-look? (decoration-spec d)) (<= from (decoration-from d) to)))
      (decoration-spec d)))
  (define looks (append (if first? '() (looks-of (decorations-of f line-start line-start) line-start line-start))
                        (looks-of decorations start (line-end-of f start))))
  (define look (if (null? looks) no-look
                   (row-look (for/fold ([s plain-text-style]) ([l (in-list looks)]) (merge-text-styles s (style-of f (line-look-style l))))
                             (append-map line-look-gutter looks))))
  ;; the prefixes: what stands before the line's first row, and before its others
  (define (widest get) (or (for/first ([l (in-list looks)] #:unless (memv (get l) '(0 ""))) (get l)) 0))
  (define prefix (widest line-look-prefix)) (define wrap-prefix (widest line-look-wrap-prefix))
  (define prefix-style (or (for/first ([l (in-list looks)] #:unless (memv (line-look-prefix l) '(0 ""))) (line-look-prefix-style l)) 'dim))
  (define align (or (for/first ([l (in-list looks)] #:unless (eq? (line-look-align l) 'start)) (line-look-align l)) 'start))
  ;; in whole pixels, as the rows' heights are
  (define (space get) (ceiling (widest get)))
  (define w2 (prefix-width f wrap-prefix prefix-style))
  ;; the text after a short prefix, a list's bullet, starts where the other rows do when they are moved in by a width
  (define w1 (cond [(not first?) w2]
                   [(and (string? prefix) (number? wrap-prefix)) (max (prefix-width f prefix prefix-style) w2)]
                   [else (prefix-width f prefix prefix-style)]))
  (define direction (line-direction f start))
  (define full-width (text-flow-width f))
  (define said (box-said f looks))
  (define (inset side) (if said (box-inset f said side) 0))
  (define indent-start (+ (widest line-look-indent-start) (inset 'start))) (define indent-end (+ (widest line-look-indent-end) (inset 'end)))
  ;; the indent and the prefixes are at the side the line starts on, which without a width is the left for every line
  (define from-right? (and full-width (eq? direction 'rtl)))
  (define start-room (+ indent-start (min w1 w2)))
  (define shift (if from-right? indent-end start-room))
  (define width (and full-width (max 20 (- full-width start-room indent-end))))
  (define prefix-x (if from-right? (+ indent-end width (min w1 w2)) indent-start))
  (define stops (or (for/first ([l (in-list looks)] #:when (pair? (line-look-tab-stops l))) (line-look-tab-stops l)) '()))
  (define-values (segs unset-runs paints spots tab-marks) (shown f start end decorations (row-look-style look) width #:set-tabs? (and (pair? stops) direction)))
  (define-values (runs stretched? leaders)
    (if (null? tab-marks)
        (values unset-runs #t '())
        (apply values
               (cache-ref! (text-flow-cache f) (list 'tabs unset-runs stops width direction w1 w2 indent-start)
                           (lambda ()
                             (define-values (runs stretched? leaders)
                               (tabs-set unset-runs (map car tab-marks) stops width direction
                                         (+ indent-start w1) (+ indent-start w2) (* 8 (text-layout-width (lay-plain f "\u00A0" #f)))))
                             (list runs stretched? leaders))))))
  (define justify? (and width stretched? (eq? align 'justify)))
  (define key (list runs width direction (- w1 w2) justify?))
  (define layout (cache-ref! (text-flow-cache f) key
                             (lambda () (lay-out-text runs #:width width #:direction direction #:indent (- w1 w2) #:justify? justify?))))
  (define lines (text-layout-lines layout))
  ;; the last row of a piece that stops short of its line may not be full: the next piece starts with it. So the last row of a layout,
  ;; which is not justified, is shown only where the line ends
  (define-values (kept next)
    (cond
      [complete? (values (length lines) (cond [(= end (high-of f)) #f] [else (or (after-break t end) end)]))]
      [(and width (> (length lines) 1))
       (define-values (p _side) (shown->text segs start (layout-line-from (last lines)) 'after))
       (if (> p start) (values (sub1 (length lines)) p) (values (length lines) end))]
      [else (values (length lines) end)]))
  (define base (text-flow-base f))
  (define joined? (and next (not (and complete? (after-break t end) #t))))
  (define-values (above? below?)
    (if said
        (values (and first? (> start (low-of f)) (in-box? f said (sub1 start)))
                (and next (not joined?) (in-box? f said next)))
        (values #f #f)))
  (define (pad side there?) (if (and said there?) (ceiling (box-inset f said side)) 0))
  (define rtl? (text-layout-rtl? layout))
  (define spacing (or (for/or ([l (in-list looks)]) (line-look-line-spacing l)) (text-flow-spacing f)))
  (define rows
    (for/vector ([ln (in-list lines)] [i (in-range kept)])
      (define-values (a _a) (if (= i 0) (values start 'after) (shown->text segs start (layout-line-from ln) 'after)))
      (define-values (b _b) (cond [(= i (sub1 kept)) (values (if complete? end next) 'before)]
                                  [else (shown->text segs start (layout-line-from (list-ref lines (add1 i))) 'after)]))
      (define box? (for/or ([s (in-list spots)]) (and (spot-box? s) (<= (layout-line-from ln) (spot-at s)) (< (spot-at s) (layout-line-to ln)))))
      (define h (max (layout-line-height ln) (if (or box? (= (layout-line-from ln) (layout-line-to ln))) (layout-line-height base) 0)))
      ;; the spacing is of the text: a tall image is not given a share of its own height
      (define full (ceiling (+ h (* (sub1 spacing) (if box? (layout-line-height base) h)))))
      (define-values (top? bottom?) (values (and first? (= i 0)) (and (not joined?) (= i (sub1 kept)))))
      (define pad-above (pad 'top (and top? (not above?)))) (define pad-below (pad 'bottom (and bottom? (not below?))))
      (define before (+ pad-above (if top? (space line-look-space-before) 0)))
      (define after (+ pad-below (if bottom? (space line-look-space-after) 0)))
      (list i a b ln (+ before full after) (+ before (floor (/ (- full h) 2))) (aligned-by align rtl? ln width) before after pad-above pad-below)))
  (define p (piece start end next joined? (make-vector kept #f) first? layout segs paints look shift
                   prefix wrap-prefix prefix-x spots prefix-style
                   (for/list ([t (in-list tab-marks)] [leader (in-list leaders)] #:when leader) (vector (car t) leader (cdr t)))
                   (and said
                        (let ([at-start (- indent-start (inset 'start))] [at-end (- indent-end (inset 'end))])
                          (frame (if from-right? at-end at-start) (and full-width (max 20 (- full-width (if from-right? at-start at-end))))
                                 (box-lines f said from-right?) (box-ground f said) above? below?)))))
  (for ([r (in-vector rows)]) (vector-set! (block-rows p) (car r) (apply text-row p r)))
  p)
;; ---- a paragraph's box ------------------------------------------------------------------------------
;; What the looks of a line say of its borders and its background is (list borders background indent-start indent-end), or #f for neither.
;; Lines one after another of which the same is said are in one box: no border and no pad is between them, and the space there is the box's.

(define (box-said f looks)
  (define l (for/first ([l (in-list looks)] #:when (or (line-look-borders l) (fill-color f (line-look-background l)))) l))
  (and l (list (or (line-look-borders l) '(#f #f #f #f)) (line-look-background l) (line-look-indent-start l) (line-look-indent-end l))))
(define (box-border said side) (list-ref (first said) (case side [(top) 0] [(end) 1] [(bottom) 2] [else 3])))
(define (border-width b) (cond [(not b) 0] [(pair? b) (car b)] [else b]))
(define (box-ground f said) (fill-color f (second said)))
(define (box-inset f said side)
  (define b (box-border said side))
  (if (or b (box-ground f said)) (+ (frame-pad f) (border-width b)) 0))
(define (box-lines f said from-right?)
  (for/list ([side (in-list (if from-right? '(top start bottom end) '(top end bottom start)))])
    (define b (box-border said side))
    (and b (cons (border-width b) (or (and (pair? b) (fill-color f (cadr b))) (text-flow-ink f))))))
;; Whether the line that pos is on is in the box of which this is said.
(define (in-box? f said pos)
  (define line (line-of f pos))
  (and (not (table-at f pos))
       (equal? said (box-said f (for/list ([d (in-list (decorations-of f (car line) (cdr line)))]
                                           #:when (and (eq? (decoration-kind d) 'line) (line-look? (decoration-spec d)) (<= (car line) (decoration-from d) (cdr line))))
                                  (decoration-spec d))))))

;; How far a row moves from where the layout has it, which is at the start of its width: the left, or for a line that reads
;; from the right the right. With no width there is no other edge to go to, and a row wider than its width stays.
;; A justified line's rows fill the width already, and its last stands at the start.
(define (aligned-by align rtl? ln width)
  (define free (if width (max 0 (if rtl? (layout-line-x ln) (- width (layout-line-x ln) (layout-line-width ln)))) 0))
  (define by (case align [(center) (/ free 2)] [(end) free] [else 0]))
  (if rtl? (- by) by))
(define (grapheme-end t p)
  (define from (max 0 (- p 32)))
  (+ from (grapheme-floor (rope-ref-string t from (min (rope-length t) (+ p 32))) (- p from))))
(define (prefix-width f p style) (if (string? p) (if (string=? p "") 0 (text-layout-width (lay-plain f p style))) p))
(define (lay-plain f s style)
  (define run (styled-run s (flow-style-font f style) (flow-style-ink f style)))
  (cache-ref! (text-flow-cache f) (list 'plain run) (lambda () (lay-out-text (list run)))))

;; A paragraph reads the way its first letter does, and every piece of it as the first one. One with no letters, such as a number, reads the way
;; its table does.
(define (line-direction f pos)
  (define ls (line-start-of f pos))
  (define s (rope-ref-string (text-flow-text f) ls (min (line-end-of f pos) (+ ls 200))))
  (or (for/first ([c (in-string s)] #:when (or (char-alphabetic? c) (right-to-left? c))) (if (right-to-left? c) 'rtl 'ltr)) (text-flow-unlettered f)))
(define (right-to-left? c)
  (define n (char->integer c))
  (and (>= n #x590) (or (<= n #x8FF) (<= #xFB1D n #xFDFF) (<= #xFE70 n #xFEFE) (<= #x10800 n #x10FFF) (<= #x1E800 n #x1EFFF))
       (memq (char-general-category c) '(lo lm)) #t))

;; ---- what is shown --------------------------------------------------------------------------------

;; Characters a paragraph cannot hold, each shown as one that it can.
(define (showable s)
  (if (regexp-match? #rx"[\r\u2028\u2029]" s)
      (list->string (for/list ([c (in-string s)]) (case c [(#\return) #\u240D] [(#\u2028 #\u2029) #\u23CE] [else c])))
      s))

;; -> segments, styled runs (at least one), paints, spots and tabs, for the text in [start, end], in rows of width.
;; set-tabs?: #f for tabs as the layout has them, or the direction of a line whose tabs get a width of their own (tab-stops.rkt). Each is a box
;; then, which unlike a tab goes the way of the letters around it; so among letters of the other direction it stands between two marks.
(define (shown f start end decorations line-style width #:set-tabs? [set-tabs? #f])
  (define t (text-flow-text f))
  (define str (rope-ref-string t start end))
  (define units (for/list ([u (in-list (units-in f start end))]
                           #:when (and (< (vector-ref u 0) end) (> (vector-ref u 1) start)))
                  (vector (max start (vector-ref u 0)) (vector-ref u 1) (vector-ref u 2))))
  (define extras
    (sort (for/list ([d (in-list decorations)]
                     #:when (and (eq? (decoration-kind d) 'widget) (shown-as? (decoration-spec d)) (<= start (decoration-from d) end)))
            d)
          (lambda (a b) (or (< (decoration-from a) (decoration-from b))
                            (and (= (decoration-from a) (decoration-from b)) (eq? (decoration-side a) 'before) (eq? (decoration-side b) 'after))))))
  (define styles (style-runs f start end decorations line-style))
  (define segs '()) (define runs '()) (define paints '()) (define spots '()) (define tabs '()) (define at 0)
  (define mark (and set-tabs? (or (eq? set-tabs? 'rtl) (for/or ([c (in-string str)]) (right-to-left? c))) (if (eq? set-tabs? 'rtl) "\u200F" "\u200E")))
  (define (add-tab! pos st)
    (define (add-mark!)
      (when mark
        (define a at)
        (add-run! mark plain-text-style)
        (set! segs (cons (seg 'virtual pos pos a at) segs))))
    (add-mark!)
    (define a at)
    (define ln (car (text-layout-lines (lay-plain f " " st))))
    (define up (- (layout-line-baseline ln) (layout-line-top ln)))
    (set! tabs (cons (cons at st) tabs))
    (add! (make-box-run (font-of f st) (ink-of f st) 0 up (- (layout-line-height ln) up)) st)
    (set! segs (cons (seg 'text pos (add1 pos) a at) segs))
    (add-mark!))
  (define (add-run! s st) (add! (styled-run s (font-of f st) (ink-of f st)) st))
  (define (add! run st)
    (define n (string-length (styled-run-text run))) (define ink (styled-run-ink run))
    (set! runs (cons run runs))
    (when (or (text-style-background st) (memq (text-style-underline st) '(line wavy)) (eq? (text-style-strike st) 'line))
      (set! paints (cons (paint at (+ at n) st ink) paints)))
    (set! at (+ at n)))
  (define (add-shown! kind from to spec)
    (define a at)
    (when (visible? spec)
      (define st (merge-text-styles line-style (style-of f (shown-as-style spec))))
      (define c (shown-as-content spec))
      (cond
        [(string? c) (add-run! c st) (set! spots (cons (spot c from to a at #f 0 0 0) spots))]
        [else (define-values (w ascent h) (box-place f c width))
              (set! spots (cons (spot c from to a (add1 a) #t w ascent h) spots))
              (add! (make-box-run (font-of f st) (ink-of f st) w ascent (- h ascent)) st)]))
    (set! segs (cons (seg (if (and (eq? kind 'replaced) (= a at)) 'hidden kind) from to a at) segs)))
  (define (add-text! from to)
    (define tab (and set-tabs? (for/first ([c (in-string str (- from start) (- to start))] [p (in-naturals from)] #:when (char=? c #\tab)) p)))
    (cond
      [tab
       (when (< from tab) (add-letters! from tab))
       (add-tab! tab (or (for/last ([v (in-list styles)] #:when (<= (vector-ref v 0) tab)) (vector-ref v 2)) line-style))
       (when (< (add1 tab) to) (add-text! (add1 tab) to))]
      [else (add-letters! from to)]))
  (define (add-letters! from to)
    (define a at)
    (set! styles
          (let loop ([rs styles])
            (define r (car rs))
            (define x (max from (vector-ref r 0))) (define y (min to (vector-ref r 1)))
            (when (< x y) (add-run! (showable (substring str (- x start) (- y start))) (vector-ref r 2)))
            (if (and (< (vector-ref r 1) to) (pair? (cdr rs))) (loop (cdr rs)) rs)))
    (set! segs (cons (seg 'text from to a at) segs)))
  (let loop ([p start] [units units] [extras extras])
    (define u (and (pair? units) (car units)))
    (define x (and (pair? extras) (car extras)))
    (cond
      [(and x (<= (decoration-from x) p))
       ;; one inside what is not shown is not shown either
       (when (= (decoration-from x) p) (add-shown! 'virtual p p (decoration-spec x)))
       (loop p units (cdr extras))]
      [(and u (<= (vector-ref u 0) p))
       (add-shown! 'replaced (vector-ref u 0) (vector-ref u 1) (vector-ref u 2))
       (loop (vector-ref u 1) (cdr units) extras)]
      [(< p end)
       (define stop (min end (if u (vector-ref u 0) end) (if x (decoration-from x) end)))
       (add-text! p stop)
       (loop stop units extras)]))
  (values (reverse segs)
          (if (null? runs) (list (styled-run "" (font-of f line-style) (ink-of f line-style))) (reverse runs))
          (reverse paints)
          (reverse spots)
          (reverse tabs)))
(define (visible? spec) (and spec (not (equal? (shown-as-content spec) ""))))
;; -> width, how far it stands over the baseline, height. No wider than a row; an image keeps its proportions.
(define (box-place f c width)
  (cond
    [(inline-image? c)
     (define w (inline-image-width c)) (define h (inline-image-height c))
     (define k (if (and width (> w width)) (/ width w) 1))
     (values (* k w) (* k h) (* k h))]
    [else
     (define-values (w h) ((text-flow-view-size f) c))
     (define ln (text-flow-base f))
     (define up (- (layout-line-baseline ln) (layout-line-top ln)))
     (values (max 1 (if width (min w width) w)) (+ up (/ (- h (layout-line-height ln)) 2)) (max 1 h))]))

;; The styles of [start, end): a list of (vector from to style) that covers it, each place's marks merged from the
;; lowest priority to the highest, and in the sources' order where that is equal.
(define (style-runs f start end decorations line-style)
  (define marks
    (for/list ([d (in-list decorations)] [i (in-naturals)]
               #:when (and (eq? (decoration-kind d) 'mark) (styled? (decoration-spec d))
                           (< (decoration-from d) end) (> (decoration-to d) start)))
      (vector (max start (decoration-from d)) (min end (decoration-to d)) (styled-priority (decoration-spec d)) i
              (styled-style (decoration-spec d)))))
  (cond
    [(null? marks) (list (vector start (max end start) line-style))]
    [else
     (define by-start (sort marks < #:key (lambda (m) (vector-ref m 0))))
     (define stops (sort (remove-duplicates (append (list start end) (map (lambda (m) (vector-ref m 0)) marks) (map (lambda (m) (vector-ref m 1)) marks)) =) <))
     (define merged (make-hash))
     (define (merge active)
       (define names (map (lambda (m) (vector-ref m 4))
                          (sort active (lambda (a b) (or (< (vector-ref a 2) (vector-ref b 2))
                                                         (and (= (vector-ref a 2) (vector-ref b 2)) (< (vector-ref a 3) (vector-ref b 3))))))))
       (hash-ref! merged names
                  (lambda () (for/fold ([s line-style]) ([n (in-list names)]) (merge-text-styles s (style-of f n))))))
     (for/fold ([out '()] [active '()] [rest by-start] #:result (reverse out)) ([a (in-list stops)] [b (in-list (cdr stops))])
       (define-values (starting later) (splitf-at rest (lambda (m) (= (vector-ref m 0) a))))
       (define now (filter (lambda (m) (> (vector-ref m 1) a)) (append starting active)))
       (values (cons (vector a b (if (null? now) line-style (merge now))) out) now later))]))

;; ---- between the text and what is shown -------------------------------------------------------------

;; A position of the text as one of the string shown. What is not in the text lies between 'before and 'after.
(define (text->shown segs start pos affinity)
  (define (inside s)
    (case (seg-kind s) [(text) (+ (seg-shown-from s) (- pos (seg-from s)))] [else (seg-shown-from s)]))
  (define after (for/first ([s (in-list segs)] #:when (and (not (eq? (seg-kind s) 'virtual)) (<= (seg-from s) pos) (< pos (seg-to s)))) (inside s)))
  (define before (for/last ([s (in-list segs)] #:when (and (not (eq? (seg-kind s) 'virtual)) (< (seg-from s) pos) (<= pos (seg-to s))))
                   (if (= pos (seg-to s)) (seg-shown-to s) (inside s))))
  (or (if (eq? affinity 'after) (or after before) (or before after))
      0))

;; And back. Inside something that is not the text's own characters, the nearer end of it.
(define (shown->text segs start at affinity)
  (define (side s) (if (< (- at (seg-shown-from s)) (- (seg-shown-to s) at)) (values (seg-from s) 'after) (values (seg-to s) 'before)))
  (define (within s)
    (cond [(eq? (seg-kind s) 'virtual)   ; beside it, on the nearer side
           (values (seg-from s) (if (< (- at (seg-shown-from s)) (- (seg-shown-to s) at)) 'before 'after))]
          [(eq? (seg-kind s) 'text) (values (+ (seg-from s) (- at (seg-shown-from s))) affinity)]
          [(= at (seg-shown-from s)) (values (seg-from s) affinity)]
          [(= at (seg-shown-to s)) (values (seg-to s) affinity)]
          [else (side s)]))
  (define visible (filter (lambda (s) (< (seg-shown-from s) (seg-shown-to s))) segs))
  (define s
    (if (eq? affinity 'after)
        (or (findf (lambda (s) (and (<= (seg-shown-from s) at) (< at (seg-shown-to s)))) visible)
            (findf (lambda (s) (= at (seg-shown-to s))) (reverse visible)))
        (or (findf (lambda (s) (and (< (seg-shown-from s) at) (<= at (seg-shown-to s)))) (reverse visible))
            (findf (lambda (s) (= at (seg-shown-from s))) visible))))
  (if s (within s) (values start 'after)))

;; ---- rows -----------------------------------------------------------------------------------------

(define (row-of-line p i) (vector-ref (block-rows p) (max 0 (min i (sub1 (vector-length (block-rows p)))))))
(define (line-index p y) (or (for/first ([ln (in-list (text-layout-lines (piece-layout p)))] [i (in-naturals)]
                                         #:when (< y (+ (layout-line-top ln) (layout-line-height ln)))) i) 0))

(define (flow-row-at f pos0 [affinity 'after])
  (define pos (max (low-of f) (min pos0 (high-of f))))
  (define p
    (let loop ([p (piece-at f (walk-start f pos))])
      (define next (block-next p))
      (if (and next (or (> pos next) (and (= pos next) (or (eq? affinity 'after) (not (block-joined? p))))))
          (loop (piece-at f next))
          p)))
  (define rows (block-rows p))
  (or (for/last ([r (in-vector rows)] #:when (if (or (eq? affinity 'after) (table-row? r)) (<= (flow-row-start r) pos) (< (flow-row-start r) pos))) r)
      (vector-ref rows 0)))

;; The first of the rows that start at pos's row's start: what a view that starts there shows first. A row of nothing
;; but hints starts where the next one does.
(define (flow-top-row f pos)
  (let loop ([r (flow-row-at f pos)])
    (define b (flow-row-before f r))
    (if (and b (= (flow-row-start b) (flow-row-start r))) (loop b) r)))

(define (flow-row-after f r)
  (define p (flow-row-piece r)) (define i (add1 (flow-row-index r)))
  (cond [(< i (vector-length (block-rows p))) (vector-ref (block-rows p) i)]
        [(block-next p) => (lambda (n) (vector-ref (block-rows (piece-at f n)) 0))]
        [else #f]))
(define (flow-row-before f r)
  (define p (flow-row-piece r)) (define i (sub1 (flow-row-index r)))
  (define start (block-start p))
  (cond
    [(>= i 0) (vector-ref (block-rows p) i)]
    [(= start (low-of f)) #f]
    [else
     (define first (walk-start f (sub1 start)))
     (let loop ([q (piece-at f first)])
       (if (and (block-next q) (< (block-next q) start)) (loop (piece-at f (block-next q))) (row-of-line q (vector-length (block-rows q)))))]))

;; Where a row's letters end on the right, and where they start on the left; for a row of none, where its caret is.
(define (flow-row-width r)
  (define ln (text-row-line r))
  (define cs (layout-line-clusters ln))
  (define n (vector-length cs))
  (max 0 (+ (row-shift r)
            (if (= n 0) (layout-line-x ln) (let ([c (vector-ref cs (sub1 n))]) (+ (cluster-x c) (cluster-w c)))))))
(define (flow-row-left r)
  (define ln (text-row-line r))
  (define cs (layout-line-clusters ln))
  (+ (row-shift r) (if (= (vector-length cs) 0) (layout-line-x ln) (cluster-x (vector-ref cs 0)))))

;; The caret's x on row r. A position another row shows is taken to the nearer end of this one.
(define (flow-caret-x f r pos [affinity 'after])
  (define p (flow-row-piece r))
  (define ln (text-row-line r))
  (define at (max (flow-row-start r) (min pos (flow-row-end r))))
  (define (place side)   ; as shown: hidden text at a row's edge is shown at the edge, not on the next row
    (max (layout-line-from ln) (min (layout-line-to ln) (text->shown (piece-segs p) (block-start p) at side))))
  (define first? (= (flow-row-index r) 0)) (define last? (= (add1 (flow-row-index r)) (vector-length (block-rows p))))
  (define wanted (cond [(and (= at (flow-row-start r)) (not first?)) 'after]
                       [(and (= at (flow-row-end r)) (not last?)) 'before]
                       [else affinity]))
  (define shown (place wanted))
  (define side (cond [(and (= shown (layout-line-from ln)) (not first?)) 'after]
                     [(and (= shown (layout-line-to ln)) (not last?)) 'before]
                     [else wanted]))
  (+ (row-shift r) (rect-x (text-layout-caret (piece-layout p) shown side))))

(define (flow-hit f r x)
  (define p (flow-row-piece r)) (define ln (text-row-line r))
  (define-values (at side) (text-layout-hit (piece-layout p) (- x (row-shift r)) (+ (layout-line-top ln) 0.5)))
  (define-values (pos s) (shown->text (piece-segs p) (block-start p) at side))
  (define (on-row q) (max (flow-row-start r) (min q (flow-row-end r))))
  ;; On something the text does not hold, or beside it, the nearest of the places around, as drawn: where directions
  ;; meet, that need not be the next one in the text.
  (define beside-other?
    (for/or ([sg (in-list (piece-segs p))])
      (and (memq (seg-kind sg) '(virtual replaced)) (<= (seg-shown-from sg) at (seg-shown-to sg)))))
  (define near 100)
  (cond
    [beside-other?
     (define best
       (argmin (lambda (c) (abs (- x (flow-caret-x f r (car c) (cdr c)))))
               (cons (cons (on-row pos) s)
                     (for*/list ([q (in-range (on-row (- pos near)) (add1 (on-row (+ pos near))))] [side (in-list '(after before))])
                       (cons q side)))))
     (values (car best) (cdr best))]
    [else (values (on-row pos) s)]))

;; What part of a row the characters in [from, to) cover: a list of (cons x width).
(define (flow-spans f r from to)
  (define p (flow-row-piece r))
  (define a (max from (flow-row-start r))) (define b (min to (flow-row-end r)))
  (if (< a b)
      (shown-spans p r (text->shown (piece-segs p) (block-start p) a 'after) (text->shown (piece-segs p) (block-start p) b 'before))
      '()))
(define (shown-spans p r a b)
  (define ln (text-row-line r))
  (define a* (max a (layout-line-from ln))) (define b* (min b (layout-line-to ln)))
  (if (< a* b*)
      (for/list ([s (in-list (text-layout-selection (piece-layout p) a* b*))] #:when (= (rect-y s) (layout-line-top ln)))
        (cons (+ (row-shift r) (rect-x s)) (rect-w s)))
      '()))

;; What row r shows that is not in the text, in its order: a string, an image or an element, the range of the text it
;; stands for (from = to when it stands for none), and where it is, from the row's left end and top. A string that goes on
;; in the next row is told of once, in the row where it starts.
(struct flow-shown (content from to bounds) #:transparent)
(define (flow-row-shown r)
  (define p (flow-row-piece r)) (define ln (text-row-line r))
  (for/list ([s (in-list (piece-spots p))] #:when (and (<= (layout-line-from ln) (spot-at s)) (< (spot-at s) (layout-line-to ln))))
    (define spans (shown-spans p r (spot-at s) (spot-end s)))
    (define x (if (null? spans) 0 (apply min (map car spans))))
    (define right (if (null? spans) 0 (apply max (map (lambda (sp) (+ (car sp) (cdr sp))) spans))))
    (flow-shown (spot-content s) (spot-from s) (spot-to s)
                (if (spot-box? s)
                    (rect x (- (flow-row-baseline r) (spot-ascent s)) (spot-width s) (spot-height s))
                    (rect x (flow-row-space-before r) (- right x) (flow-row-line-height r))))))

;; ---- the caret's steps ------------------------------------------------------------------------------

;; The caret's steps in one flow; flow-step and flow-move (below, with the tables) go from one cell to the next.
;; One character on in reading order. Something shown in place of text is one step; what is hidden is none, so the
;; step goes on to the next character that shows.
(define (step f pos dir)
  (define t (text-flow-text f)) (define least (low-of f)) (define len (high-of f))
  (define forward? (eq? dir 'forward))
  (let loop ([pos pos])
    (cond
      [(if forward? (>= pos len) (<= pos least)) (if forward? len least)]
      [else
       (define u (unit-over f (if forward? pos (sub1 pos))))
       (cond
         [(and u (visible-unit? u)) (vector-ref u (if forward? 1 0))]
         [u (loop (vector-ref u (if forward? 1 0)))]
         [else
          (define from (max least (- pos 64))) (define to (min len (+ pos 64)))
          (define s (rope-ref-string t from to))
          (+ from (if forward? (grapheme-next s (- pos from)) (grapheme-previous s (- pos from))))])])))
(define (visible-unit? u) (visible? (vector-ref u 2)))

;; One character left or right as drawn. At a line's end it goes on, in reading order, to the next line.
;; from: the row that the caret leaves, where that is another than the one pos is looked for in.
(define (move f pos affinity dir #:from [from #f])
  (define r (flow-row-at f pos affinity))
  (define p (flow-row-piece r))
  (define l (piece-layout p)) (define segs (piece-segs p)) (define start (block-start p))
  (define forward? (eq? (eq? dir 'right) (not (text-layout-rtl? l))))
  (define limit (layout-line-to (text-row-line (row-of-line p (vector-length (block-rows p))))))
  (define x (flow-caret-x f r pos affinity))
  ;; A place of the text beside a hint may be drawn on its other side where directions meet, so a step counts only when
  ;; it is on the way as drawn: further along the row, or on a later one.
  (define left (or from r))
  (define (on-the-way? q s)
    (define r* (flow-row-at f q s))
    (define x* (flow-caret-x f r* q s))
    (cond [(eq? left r*) (if (eq? dir 'right) (> x* (+ x 0.01)) (< x* (- x 0.01)))]
          [(eq? (flow-row-piece left) (flow-row-piece r*)) (eq? forward? (> (flow-row-index r*) (flow-row-index left)))]
          [else (eq? forward? (> (block-start (flow-row-piece r*)) (block-start (flow-row-piece left))))]))
  (define at (text->shown segs start pos affinity))
  ;; not inside something that is one step, nor only past something the text does not hold. Over a character between two runs of the
  ;; other direction the caret comes to the same position, drawn on the character's other side: that is a step.
  (define (good? to side)
    (and (not (for/or ([s (in-list segs)]) (and (not (eq? (seg-kind s) 'text)) (< (seg-shown-from s) to) (< to (seg-shown-to s)))))
         (let-values ([(q s) (shown->text segs start to side)])
           (and (or (not (= q pos)) (= to at)) (on-the-way? q s)))))
  (define-values (at* side*) (text-layout-step l at affinity dir good?))
  (if (or (and (= at at*) (eq? affinity side*)) (and (block-joined? p) (> at* limit)))
      (leave f r pos affinity dir forward?)
      (shown->text segs start at* side*)))
;; Off the end of a piece: into the next or the last one, or over the line break.
(define (leave f r pos affinity dir forward?)
  (define p (flow-row-piece r))
  (cond
    [forward?
     (cond [(not (block-next p)) (values pos affinity)]
           [(and (block-joined? p) (not (= pos (block-next p)))) (values (block-next p) 'after)]
           [(block-joined? p) (if (eq? affinity 'before) (move f pos 'after dir #:from r) (values pos affinity))]
           [else (values (block-next p) 'after)])]
    [(= (block-start p) (low-of f)) (values pos affinity)]
    [(char=? (rope-char-ref (text-flow-text f) (sub1 (block-start p))) #\newline) (values (line-end-of f (sub1 (block-start p))) 'before)]
    [(eq? affinity 'after) (move f pos 'before dir #:from r)]
    [else (values pos affinity)]))

;; ---- tables (#363) ------------------------------------------------------------------------------------
;; A table is a block with a row for each of its own. A cell's text is a flow by itself, over the same text and with the same
;; cache, as wide as the cell, so a key in a cell lays out a piece of that cell and nothing beside it.
;;
;; - Only the rows asked for are laid out. A row is as high as its highest cell. What a cell merged over several rows needs
;;   beyond the others goes to its last row, so a row's height depends on rows above it, as far up as merged cells reach.
;; - A row shows its part of a cell that is merged over several, so what is drawn is always one row, wherever the next one
;;   is. The lines keep a place each: a row can be cut between two.
;; - The table's widths are kept, but all are made narrower alike when they do not fit; columns that say none share what is
;;   left. With no width to fit, those are `loose-column` wide.
;; - Columns go the way that the first letter in the table is read, and a table read from the right stands at the right, as Word has it. Only
;;   where cells are is changed by that (mirror): what is asked by row and column is the same.

(define cell-pad-x 6)
(define cell-pad-y 3)
(define rule 1)              ; the lines between cells: one above each row and before each column, and one after the last
(define least-column 40)
(define loose-column 120)

;; edges: where each column starts, and where the last one ends. cells: what was laid out, by its place in the table.
;; mirror: #f, or for a table read from the right the place that is as far from its left end as a place counted from the start is from the right.
(struct table-layout (flow table edges cells block mirror))
(define (table-from l) (text-table-from (table-layout-table l)))
(define (table-to l) (text-table-to (table-layout-table l)))
(define (table-rows l) (block-rows (table-layout-block l)))
;; lines: (cons line y), y from the first one's top. height: theirs together.
(struct cell-layout (cell flow lines height))

(define (no-tables? f) (or (text-flow-range f) (= 0 (property-set-count (text-flow-properties f)))))
;; The table that has pos, or #f.
(define (table-at f pos)
  (define known (text-flow-tables f))
  (and (not (no-tables? f))
       (or (findf (lambda (l) (and (<= (table-from l) pos) (< pos (table-to l)))) (unbox known))
           (let ([t (read-table f pos)])
             (and t (let ([l (lay-table f t)]) (set-box! known (cons l (unbox known))) l))))))
;; The same, but #f when a fold hides it.
(define (table-over f pos)
  (define l (table-at f pos))
  (and l (not (for/or ([u (in-list (whole-units f (table-from l) (add1 (table-from l))))]) (hides? u l))) l))
(define (hides? u l) (and (<= (vector-ref u 0) (table-from l)) (>= (vector-ref u 1) (sub1 (table-to l)))))

;; last: a rich text and the tables that were read of it, as (cons document tables), or #f. This is the one place that reads
;; a table, which costs a step for each break it has. In the next text those that were read last are taken over, so that a key reads
;; the row it is in at most (tables-follow, rally #439).
(define most-followed 16)
(define (read-table f pos)
  (define cache (text-flow-cache f))
  (define last (unbox (flow-cache-reading cache)))
  (define-values (tables t) (read-again last (rich-text (text-flow-text f) (text-flow-properties f)) pos))
  (set-box! (flow-cache-reading cache) tables)
  t)
(define (read-again last d pos)
  (define same
    (cond [(not last) #f]
          [(and (eq? (rich-text-rope (car last)) (rich-text-rope d)) (eq? (rich-text-properties (car last)) (rich-text-properties d))) last]
          [else (cons d (tables-follow (if (> (length (cdr last)) most-followed) (take (cdr last) most-followed) (cdr last)) (car last) d))]))
  (define known (and same (findf (lambda (t) (and (<= (text-table-from t) pos) (< pos (text-table-to t)))) (cdr same))))
  (define t (or known (text-table-at d pos)))
  (values (cond [known same] [(not t) (or same last)] [same (list* (car same) t (cdr same))] [else (list d t)]) t))

(define (lay-table f t)
  (define rows (text-table-row-count t))
  (define b (block (text-table-from t) (text-table-to t) (text-table-to t) #f (make-vector rows #f)))
  (define edges (column-edges t (text-flow-width f) (text-flow-zoom f)))
  (define high (vector-ref edges (sub1 (vector-length edges))))
  (define mirror (and (table-from-right? f t) (if (text-flow-width f) (max high (exact-floor (- (text-flow-width f) rule))) high)))
  (define l (table-layout f t edges (make-hasheqv) b mirror))
  (for ([i (in-range rows)])
    (define-values (start end) (text-table-row-place t i))
    (vector-set! (block-rows b) i (table-row b i start (max start end) l #f)))
  l)
;; Whether the first letter in it is read from the right. Of a large table that starts with numbers only so much is looked at.
(define most-looked-at 4000)
(define (table-from-right? f t)
  (define s (rope-ref-string (text-flow-text f) (text-table-from t) (min (text-table-to t) (+ (text-table-from t) most-looked-at))))
  (for/first ([c (in-string s)] #:when (or (char-alphabetic? c) (right-to-left? c))) (right-to-left? c)))
(define (column-edges t width zoom)
  (define said (map (lambda (w) (and w (* zoom w))) (text-table-column-widths t)))
  (define room (and width (max 1 (- width rule))))
  (define open (count not said))
  (define share
    (if room (max least-column (/ (- room (apply + (filter values said))) (max 1 open))) loose-column))
  (define widths (for/list ([w (in-list said)]) (or w share)))
  (define all (apply + widths))
  (define fit (if (and room (> all room)) (/ room all) 1))
  (for/fold ([edges '(0)] [x 0] #:result (list->vector (reverse edges))) ([w (in-list widths)])
    (define end (+ x (* fit w)))
    (values (cons (exact-round end) edges) end)))

(define (cell-edges l cell)
  (define-values (edges c) (values (table-layout-edges l) (text-table-cell-column cell)))
  (define-values (from to) (values (vector-ref edges c) (vector-ref edges (+ c (text-table-cell-column-span cell)))))
  (define m (table-layout-mirror l))
  (if m (values (- m to) (- m from)) (values from to)))
(define (cell-left l cell) (let-values ([(left _right) (cell-edges l cell)]) left))
(define (cell-right l cell) (let-values ([(_left right) (cell-edges l cell)]) right))
(define (cell-stop cell) (+ (text-table-cell-row cell) (text-table-cell-row-span cell)))
(define (lay-cell l cell)
  (define f (table-layout-flow l))
  (define range (cons (text-table-cell-from cell) (text-table-cell-to cell)))
  (hash-ref! (table-layout-cells l)
             (+ (* (text-table-cell-row cell) (text-table-column-count (table-layout-table l))) (text-table-cell-column cell))
             (lambda ()
               (define own
                 (struct-copy text-flow f [width (max 20 (- (cell-right l cell) (cell-left l cell) rule (* 2 cell-pad-x)))]
                              [pieces (make-hasheqv)] [line (box #f)] [range range] [unlettered (if (table-layout-mirror l) 'rtl 'ltr)]))
               (let loop ([r (flow-row-at own (car range))] [y 0] [lines '()])
                 (if r
                     (loop (flow-row-after own r) (+ y (flow-row-height r)) (cons (cons r y) lines))
                     (cell-layout cell own (reverse lines) y))))))

(define (row-height l i)
  (define r (vector-ref (table-rows l) i))
  (define t (table-layout-table l))
  (define last? (= (add1 i) (vector-length (table-rows l))))
  (define around (+ rule (* 2 cell-pad-y) (if last? rule 0)))
  (or (table-row-known-height r)
      (let ([h (for/fold ([h (+ around (ceiling (layout-line-height (text-flow-base (table-layout-flow l)))))])
                         ([c (in-range (text-table-column-count t))])
                 (define cell (text-table-cell-ref t i c))
                 (if (= (cell-stop cell) (add1 i))
                     (max h (- (+ around (cell-layout-height (lay-cell l cell))) (rows-above l cell i)))
                     h))])
        (set-table-row-known-height! r h)
        h)))
;; How far above row i a cell starts that is seen in it.
(define (rows-above l cell i) (for/sum ([j (in-range (text-table-cell-row cell) i)]) (row-height l j)))

;; line: a line of letters. row: the row it is in, and x and y: where its left end and its top are from that row's. For a line
;; of a merged cell y may be above the row's top. inside: the cell-layout it is of, or #f.
(struct flow-place (row line x y inside))
(define (flow-place-cell p) (and (flow-place-inside p) (cell-layout-cell (flow-place-inside p))))
(define (cell-line-x l cell) (+ (cell-left l cell) rule cell-pad-x))
(define first-y (+ rule cell-pad-y))   ; the first line's top, from its cell's

;; A line of a cell, in the row where its top is.
(define (place-line l inside line)
  (define cell (cell-layout-cell inside))
  (define y0 (+ first-y (cdr (assq line (cell-layout-lines inside)))))
  (let loop ([i (text-table-cell-row cell)] [y y0])
    (define h (row-height l i))
    (if (and (>= y h) (< (add1 i) (cell-stop cell)))
        (loop (add1 i) (- y h))
        (flow-place (vector-ref (table-rows l) i) line (cell-line-x l cell) y inside))))
(define (place-row r) (flow-place r r 0 0 #f))

(define (cells-in r)
  (define t (table-layout-table (table-row-layout r)))
  (for*/list ([c (in-range (text-table-column-count t))]
              [cell (in-value (text-table-cell-ref t (flow-row-index r) c))] #:when (= c (text-table-cell-column cell)))
    cell))
(define (flow-row-places f r)
  (cond
    [(text-row? r) (list (place-row r))]
    [else
     (define l (table-row-layout r))
     (define h (flow-row-height r))
     (for*/list ([cell (in-list (cells-in r))]
                 [inside (in-value (lay-cell l cell))]
                 [above (in-value (rows-above l cell (flow-row-index r)))]
                 [line+y (in-list (cell-layout-lines inside))]
                 [y (in-value (- (+ first-y (cdr line+y)) above))]
                 #:when (and (< y h) (> (+ y (flow-row-height (car line+y))) 0)))
       (flow-place r (car line+y) (cell-line-x l cell) y inside))]))

;; The cell whose text shows a position of a table's row, and the place in it: what is typed on a line that ends a row would
;; be a cell more, so such a position is taken to the end of the cell before it.
(define (cell-for t r pos affinity)
  (define cell (text-table-cell-at t pos))
  (if cell
      (values cell (max (text-table-cell-from cell) (min pos (text-table-cell-to cell))) affinity)
      (let ([last (text-table-cell-ref t (flow-row-index r) (sub1 (text-table-column-count t)))])
        (values last (text-table-cell-to last) 'before))))
(define (flow-place-at f pos [affinity 'after])
  (define r (flow-row-at f pos affinity))
  (cond
    [(text-row? r) (place-row r)]
    [else
     (define l (table-row-layout r))
     (define-values (cell at side) (cell-for (table-layout-table l) r pos affinity))
     (define inside (lay-cell l cell))
     (place-line l inside (flow-row-at (cell-layout-flow inside) at side))]))

(define (column-at l x0)
  (define edges (table-layout-edges l))
  (define x (if (table-layout-mirror l) (- (table-layout-mirror l) x0) x0))
  (or (for/last ([c (in-range (sub1 (vector-length edges)))] #:when (<= (vector-ref edges c) x)) c) 0))
(define (cell-under r x)
  (define l (table-row-layout r))
  (text-table-cell-ref (table-layout-table l) (flow-row-index r) (column-at l x)))
;; The line nearest a point of row r: in a table, of the cell there.
(define (flow-place-in f r x y)
  (cond
    [(text-row? r) (place-row r)]
    [else
     (define l (table-row-layout r))
     (define cell (cell-under r x))
     (define inside (lay-cell l cell))
     (define top (- first-y (rows-above l cell (flow-row-index r))))
     (define lines (cell-layout-lines inside))
     (define line+y (or (for/last ([q (in-list lines)] #:when (<= (+ top (cdr q)) y)) q) (car lines)))
     (flow-place r (car line+y) (cell-line-x l cell) (+ top (cdr line+y)) inside)]))
;; The line above or below a place: the next of its cell, then of the cell above or below that one at x, then the row
;; before or after the table; #f at the text's start and end.
(define (flow-place-beside f p x dir)
  (define down? (eq? dir 'down))
  (define next (if down? flow-row-after flow-row-before))
  (define (enter r)
    (cond
      [(not r) #f]
      [(text-row? r) (place-row r)]
      [else
       (define l (table-row-layout r))
       (define inside (lay-cell l (cell-under r x)))
       (place-line l inside (car ((if down? first last) (cell-layout-lines inside))))]))
  (define inside (flow-place-inside p))
  (cond
    [(not inside) (enter (next f (flow-place-row p)))]
    [(next (cell-layout-flow inside) (flow-place-line p)) => (lambda (line) (place-line (table-row-layout (flow-place-row p)) inside line))]
    [else
     (define rows (table-rows (table-row-layout (flow-place-row p))))
     (define cell (cell-layout-cell inside))
     (define i (if down? (cell-stop cell) (sub1 (text-table-cell-row cell))))
     (enter (if (< -1 i (vector-length rows))
                (vector-ref rows i)
                (next f (vector-ref rows (if down? (sub1 (vector-length rows)) 0)))))]))

(define (flow-x-at f pos [affinity 'after]) (let ([p (flow-place-at f pos affinity)]) (+ (flow-place-x p) (flow-caret-x f (flow-place-line p) pos affinity))))
;; n lines down from the one that shows pos (up below 0), or as many as there are: how many, and the place nearest x in the last of them.
(define (rows-on f pos affinity x n)
  (define-values (p gone)
    (for/fold ([p (flow-place-at f pos affinity)] [gone 0]) ([_ (in-range (abs n))])
      (define q (flow-place-beside f p x (if (> n 0) 'down 'up)))
      #:break (not q)
      (values q (add1 gone))))
  (cond [(= gone 0) (values 0 pos affinity)]
        [else (define-values (q side) (flow-hit f (flow-place-line p) (- x (flow-place-x p)))) (values gone q side)]))

(define (flow-table-at f pos) (let ([l (table-over f pos)]) (and l (table-layout-table l))))
(define (flow-row-table r) (and (table-row? r) (table-layout-table (table-row-layout r))))
;; How far right a row reaches.
(define (flow-row-right r)
  (if (text-row? r)
      (flow-row-width r)
      (let* ([l (table-row-layout r)] [edges (table-layout-edges l)]) (+ rule (or (table-layout-mirror l) (vector-ref edges (sub1 (vector-length edges))))))))
;; bounds: its part of the row, from the row's left end and top
(struct flow-cell (cell bounds) #:transparent)
(define (flow-row-cells r)
  (if (text-row? r)
      '()
      (let ([l (table-row-layout r)])
        (for/list ([cell (in-list (cells-in r))])
          (flow-cell cell (rect (cell-left l cell) 0 (- (cell-right l cell) (cell-left l cell)) (flow-row-height r)))))))

;; -> the table that has pos, the cell it is in, or #f where no caret can stand, and that cell's flow
(define (cell-around f pos)
  (define l (table-over f pos))
  (define t (and l (table-layout-table l)))
  (define cell (and t (text-table-cell-at t pos)))
  (define on? (and cell (<= (text-table-cell-from cell) pos (text-table-cell-to cell))))
  (values t (and on? cell) (and on? (cell-layout-flow (lay-cell l cell)))))
(define (flow-for f pos) (let-values ([(_t _cell own) (cell-around f pos)]) (or own f)))
(define (flow-cell-range f pos)
  (define t (flow-table-at f pos))
  (define cell (and t (text-table-cell-at t pos)))
  (and cell (cons (text-table-cell-from cell) (text-table-cell-to cell))))
(define (cells-of t) (append-map text-table-row-cells (text-table-rows t)))
(define (flow-stop f pos dir)
  (define t (flow-table-at f pos))
  (define cell (and t (text-table-cell-at t pos)))
  (cond
    [(or (not t) (and cell (<= (text-table-cell-from cell) pos (text-table-cell-to cell)))) pos]
    [(eq? dir 'forward) (or (for/first ([c (in-list (cells-of t))] #:when (> (text-table-cell-from c) pos)) (text-table-cell-from c))
                            (text-table-to t))]
    [else (or (for/last ([c (in-list (cells-of t))] #:when (< (text-table-cell-to c) pos)) (text-table-cell-to c))
              (text-table-from t))]))
;; Out of a cell: into the next one or the one before it, or out of the table; #f at the text's start.
(define (cross f t cell dir)
  (define cells (cells-of t))
  (cond
    [(eq? dir 'forward) (define next (cdr (memq cell cells))) (if (pair? next) (text-table-cell-from (car next)) (text-table-to t))]
    [(for/last ([c (in-list cells)] #:break (eq? c cell)) c) => text-table-cell-to]
    [(= (text-table-from t) 0) #f]
    [else (flow-stop f (line-end-of f (sub1 (text-table-from t))) 'back)]))

(define (flow-step f pos dir)
  (define-values (t cell own) (cell-around f pos))
  (cond
    [(not t) (flow-stop f (step f pos dir) dir)]
    [(not cell) (flow-stop f pos dir)]
    [else (define q (step own pos dir)) (if (= q pos) (or (cross f t cell dir) pos) q)]))
(define (flow-move f pos affinity dir)
  (define-values (t cell own) (cell-around f pos))
  (cond
    [(not t)
     (define-values (p side) (move f pos affinity dir))
     (define stop (flow-stop f p (if (> p pos) 'forward 'back)))
     (values stop (if (= stop p) side (if (> p pos) 'after 'before)))]
    [else
;; from cell to cell as the columns go, whichever way a cell's own text is read
     (define forward? (eq? (eq? dir 'right) (not (table-layout-mirror (table-over f pos)))))
     (define way (if forward? 'forward 'back))
     (define (out q) (if q (values q (if forward? 'after 'before)) (values pos affinity)))
     (cond
       [(not cell) (out (flow-stop f pos way))]
       [else
        (define-values (p side) (move own pos affinity dir))
        (if (and (= p pos) (eq? side affinity)) (out (cross f t cell way)) (values p side))])]))

;; A table's row at x, y: each cell's fill, then what over draws in the cell's part of the row, then the lines around them.
;; Its text is drawn a line at a time, by draw-flow-row!.
(define (draw-flow-cells! g f r x y #:line line #:over [over void])
  (when (table-row? r)
    (define cells (flow-row-cells r))
    (define h (flow-row-height r)) (define i (flow-row-index r))
    (define last? (= (add1 i) (vector-length (table-rows (table-row-layout r)))))
    (for ([c (in-list cells)])
      (define b (rect-translate (flow-cell-bounds c) x y))
      (define fill (fill-color f (hash-ref (text-table-cell-properties (flow-cell-cell c)) 'fill #f)))
      (when fill (fill-rect! g fill (rect-x b) (rect-y b) (rect-w b) (rect-h b)))
      (over (flow-cell-cell c) b))
    (when line
      (for ([c (in-list cells)])
        (define b (rect-translate (flow-cell-bounds c) x y))
        (fill-rect! g line (rect-x b) (rect-y b) rule (rect-h b))
        (when (= (text-table-cell-row (flow-cell-cell c)) i) (fill-rect! g line (rect-x b) (rect-y b) (rect-w b) rule))
        (when last? (fill-rect! g line (rect-x b) (+ y (- h rule)) (rect-w b) rule)))
      (fill-rect! g line (+ x (- (flow-row-right r) rule)) y rule h))))
;; A cell's 'fill is any value that a program gives a meaning: one that names no colour is not shown.
(define (fill-color f v)
  (cond [(symbol? v) (and (hash-has-key? (theme-colors (text-flow-theme f)) v) (flow-color f v))]
        [(color/c v) (flow-color f v)]
        [else #f]))

;; ---- blocks (#467) ----------------------------------------------------------------------------------
;; A block is what is laid out at once and can be measured by itself: a piece of a line, or a table's row. Every row is in
;; one. A line longer than a piece is several, joined.
;;   (flow-block-at f pos)      the block that has pos; (flow-block-after f b), the one after it, or #f
;;   (flow-row-in-block f r)    -> where r's block starts, and how far r is below its top
;;   (flow-block-row f start y) -> the row y below the top of the block that starts there, and how far below the row's top
;;   (flow-table-row-at f pos)  what a table's row at pos is apart from its height, laid out or not, or #f when no table shows there
;;   (flow-afresh f)            the same flow with nothing laid out and a cache of its own: what is laid out by it goes with it
;;   (flow-measures-as? f g)    whether a block that says the same is as high in both
;;   (flow-guess f lines characters)   how high so much text would be, for text that was not laid out

;; end: where the next block starts, or for the last one the place after the text's end, so that every place is in one. rows, height:
;; of all of it. joined?: the next block goes on from it, and may change with it. shape: of a table's row, what its height goes by besides
;; its text: where the columns are, whether it is the last, whether a merged cell comes from the row above it, and whether one goes on
;; below it. sized: the elements in it, each with the size it was laid out with.
;; boxed?: whether it is in a paragraph's box, and so what is drawn and left free above and below it goes by the paragraphs beside it.
(struct flow-block (start end rows height joined? shape sized boxed?))
(struct flow-table-row (start end shape))
(struct flow-shape (columns last? above? below?) #:transparent)

(define (flow-block-at f pos) (row-block f (flow-row-at f (min pos (rope-length (text-flow-text f))))))
(define (flow-block-after f b)
  (and (<= (flow-block-end b) (rope-length (text-flow-text f))) (flow-block-at f (flow-block-end b))))
(define (flow-block-start-of r) (if (table-row? r) (flow-row-start r) (block-start (flow-row-piece r))))
(define (row-block f r)
  (define p (flow-row-piece r))
  (define after (or (block-next p) (add1 (rope-length (text-flow-text f)))))
  (cond
    [(table-row? r)
     (define l (table-row-layout r)) (define i (flow-row-index r))
     (define facts (row-facts l i after))
     (flow-block (flow-row-start r) (flow-table-row-end facts) 1 (row-height l i) (flow-shape-below? (flow-table-row-shape facts)) (flow-table-row-shape facts)
                 (for*/list ([cell (in-list (cells-in r))] #:when (= i (text-table-cell-row cell))
                             [own (in-value (cell-layout-flow (lay-cell l cell)))]
                             [(_start q) (in-hash (text-flow-pieces own))] #:when (piece? q)
                             [sized (in-list (sized-in f q))])
                   sized)
                 #f)]
    [else
     (flow-block (block-start p) after (vector-length (block-rows p)) (for/sum ([q (in-vector (block-rows p))]) (flow-row-height q))
                 (and (block-joined? p) #t) #f (sized-in f p) (and (piece-box p) #t))]))
(define (sized-in f p)
  (for/list ([s (in-list (piece-spots p))] #:when (inline-view? (spot-content s))) (cons (spot-content s) (flow-view-size f (spot-content s)))))
(define (flow-view-size f v) (let-values ([(w h) ((text-flow-view-size f) v)]) (size w h)))
(define (goes-on-below? l i)
  (define t (table-layout-table l))
  (for/or ([c (in-range (text-table-column-count t))]) (> (cell-stop (text-table-cell-ref t i c)) (add1 i))))

(define (flow-row-in-block f r)
  (values (flow-block-start-of r)
          (if (table-row? r) 0 (for/sum ([q (in-vector (block-rows (flow-row-piece r)) 0 (flow-row-index r))]) (flow-row-height q)))))
(define (flow-block-row f start y)
  (define r (flow-row-at f start))
  (cond
    [(table-row? r) (values r (min y (flow-row-height r)))]
    [else
     (define rows (block-rows (flow-row-piece r)))
     (let loop ([i 0] [y y])
       (define q (vector-ref rows i))
       (cond [(and (>= y (flow-row-height q)) (< (add1 i) (vector-length rows))) (loop (add1 i) (- y (flow-row-height q)))]
             [else (values q (min y (flow-row-height q)))]))]))
(define (flow-table-row-at f pos)
  (define l (table-over f pos))
  (and l (row-facts l (or (for/last ([r (in-vector (table-rows l))] [i (in-naturals)] #:when (<= (flow-row-start r) pos)) i) 0) (table-to l))))
;; after: where the block after the table starts
(define (row-facts l i after)
  (define rows (table-rows l))
  (define last? (= (add1 i) (vector-length rows)))
  (flow-table-row (flow-row-start (vector-ref rows i)) (if last? after (flow-row-start (vector-ref rows (add1 i))))
                  (flow-shape (table-layout-edges l) last? (and (> i 0) (goes-on-below? l (sub1 i))) (goes-on-below? l i))))

(define (flow-afresh f)
  (define own (make-flow-cache (flow-cache-reading (text-flow-cache f))))   ; one reading for all of them: what one reads, no other reads again (rally #529)
  (struct-copy text-flow f [cache own] [pieces (make-hasheqv)] [ranges (make-hash)] [line (box #f)] [tables (box '())]))
(define (flow-measures-as? f g)
  (and (eq? (text-flow-theme f) (text-flow-theme g)) (equal? (text-flow-font f) (text-flow-font g))
       (equal? (text-flow-width f) (text-flow-width g)) (= (text-flow-spacing f) (text-flow-spacing g)) (= (text-flow-zoom f) (text-flow-zoom g))))
(define (flow-guess f lines characters)
  (define line (layout-line-height (text-flow-base f)))
  (define across (and (text-flow-width f) (/ (text-flow-width f) (max 1 (text-layout-width (lay-plain f "0" #f))))))
  (* (ceiling (* line (text-flow-spacing f))) (+ lines (if across (/ characters (max 1 across)) 0))))

;; ---- drawing --------------------------------------------------------------------------------------

;; What of its paragraph's box is behind a row at x, y: the background and the borders. It goes under everything that is drawn of any row.
(define (flow-row-boxed? r) (and (piece-box (flow-row-piece r)) #t))
(define (draw-flow-box! g f r x y)
  (define b (piece-box (flow-row-piece r)))
  (when b
    (define-values (first? last?) (values (and (flow-row-first? r) (not (frame-above? b))) (and (flow-row-last? r) (not (frame-below? b)))))
    (define top (+ y (if first? (- (flow-row-space-before r) (text-row-pad-above r)) 0)))
    (define bottom (+ y (- (flow-row-height r) (if last? (- (flow-row-space-after r) (text-row-pad-below r)) 0))))
    (define-values (over right under left) (apply values (frame-lines b)))
    (define from (+ x (frame-left b)))
    (define to (+ x (or (frame-right b) (+ (flow-row-width r) (if (or right (frame-ground b)) (+ (frame-pad f) (if right (car right) 0)) 0)))))
    (define-values (w h) (values (max 0 (- to from)) (max 0 (- bottom top))))
    (when (frame-ground b) (fill-rect! g (frame-ground b) from top w h))
    (when left (fill-rect! g (cdr left) from top (car left) h))
    (when right (fill-rect! g (cdr right) (- to (car right)) top (car right) h))
    (when (and first? over) (fill-rect! g (cdr over) from top w (car over)))
    (when (and last? under) (fill-rect! g (cdr under) from (- bottom (car under)) w (car under)))))

;; What stands before a row, its line's prefix where it is a string, or #f; and where that is, from the row's left end and top.
(define (flow-row-prefix r)
  (define p (flow-row-piece r))
  (define prefix (if (flow-row-first? r) (piece-prefix p) (piece-wrap-prefix p)))
  (and (string? prefix) (not (string=? prefix "")) prefix))
(define (flow-row-prefix-bounds f r)
  (define p (flow-row-piece r))
  (define w (prefix-width f (or (flow-row-prefix r) "") (piece-prefix-style p)))
  (define x (+ (piece-prefix-x p) (text-row-aligned r)))
  (rect (if (and (flow-row-rtl? r) (text-flow-width f)) (- x w) x) (flow-row-space-before r) w (flow-row-line-height r)))

;; The row's text at x, y (its top left corner), its marks' backgrounds under it and lines over it.
;; under: called between the two, to draw what lies under the text and over the backgrounds: the selection.
(define (draw-flow-row! g f r x y #:under [under void])
  (define p (flow-row-piece r)) (define ln (text-row-line r))
  (define h (flow-row-line-height r)) (define line-y (+ y (flow-row-space-before r)))
  (define top (+ y (text-row-above r)))
  (define baseline (+ y (flow-row-baseline r)))
  ;; proc: called with each stretch of the row that has a value, its x and its width. Neighbours of one value are one
  ;; stretch, so a match over a keyword and a string is one rectangle.
  (define (each-span value-of proc)
    (for* ([v (in-list (stretches (piece-paints p) value-of))]
           [s (in-list (shown-spans p r (vector-ref v 0) (vector-ref v 1)))])
      (proc (vector-ref v 2) (+ x (car s)) (cdr s))))
  (each-span (lambda (pt) (text-style-background (paint-style pt)))
             (lambda (bg sx w) (fill-rect! g (flow-color f bg) sx line-y w h)))
  (under)
  (define prefix (flow-row-prefix r))
  ;; it goes with the letters it stands before
  (when prefix
    (draw-flow-text! g f prefix (piece-prefix-style p) (+ x (piece-prefix-x p) (text-row-aligned r)) baseline
                     #:right? (and (flow-row-rtl? r) (text-flow-width f) #t)))
  (draw-text-layout-line! g (piece-layout p) (flow-row-index r) (+ x (row-shift r)) top)
  (for* ([t (in-list (piece-tabs p))] [s (in-list (shown-spans p r (vector-ref t 0) (add1 (vector-ref t 0))))])
    (draw-leader! g f (vector-ref t 1) (vector-ref t 2) x (car s) (cdr s) baseline))
  (for ([b (in-list (flow-row-shown r))])
    (define c (flow-shown-content b)) (define at (flow-shown-bounds b))
    (when (inline-image? c)
      (draw-image! g (inline-image-picture c) (+ x (rect-x at)) (+ y (rect-y at)) #:size (cons (rect-w at) (rect-h at)))))
  (define ((ink-when has?) pt) (and (has? (paint-style pt)) (paint-ink pt)))
  (define under-y (+ (round baseline) 2))
  (each-span (ink-when (lambda (st) (eq? (text-style-underline st) 'line))) (lambda (ink sx w) (fill-rect! g ink sx under-y w 1)))
  (each-span (ink-when (lambda (st) (eq? (text-style-underline st) 'wavy))) (lambda (ink sx w) (draw-wave! g ink sx under-y w)))
  (each-span (ink-when (lambda (st) (eq? (text-style-strike st) 'line)))
             (lambda (ink sx w) (fill-rect! g ink sx (round (- baseline (* 0.28 (layout-line-height ln)))) w 1))))
;; Dots or a line from `from` on, `width` long, in a row at x. The dots of all rows stand one below another.
(define (draw-leader! g f leader style x from width baseline)
  (case leader
    [(line) (fill-rect! g (flow-style-ink f style) (+ x from) (+ (round baseline) 2) width 1)]
    [else
     (define (dots n) (string-append* (for/list ([_ (in-range n)]) ".\u00A0")))
     (define apart (/ (text-layout-width (lay-plain f (dots 10) style)) 10))
     (define first-dot (exact-ceiling (/ (+ from 2) apart)))
     (define n (- (exact-floor (/ (+ from width -2) apart)) first-dot))
     (when (> n 0) (draw-flow-text! g f (dots n) style (+ x (* first-dot apart)) baseline #:right? #f))]))
;; Where value-of says something of the paints, in their order: a list of (vector from to value).
(define (stretches paints value-of)
  (reverse
   (for*/fold ([out '()]) ([pt (in-list paints)] [v (in-value (value-of pt))] #:when v)
     (match out
       [(cons (vector from to (== v)) before) #:when (= to (paint-from pt)) (cons (vector from (paint-to pt) v) before)]
       [_ (cons (vector (paint-from pt) (paint-to pt) v) out)]))))
(define (draw-wave! g ink x y w)
  (for ([i (in-range 0 (ceiling (/ w 2)))])
    (fill-rect! g ink (+ x (* 2 i)) (+ y (if (even? i) 0 1)) (min 2 (- w (* 2 i))) 1)))

;; A short text of the view's own, a prefix or a line number, on a baseline; with right?, x is where it ends.
(define (draw-flow-text! g f s style x baseline #:right? right?)
  (define l (lay-plain f s style))
  (define ln (car (text-layout-lines l)))
  (draw-text-layout! g l (if right? (- x (text-layout-width l)) x) (- baseline (layout-line-baseline ln))))
