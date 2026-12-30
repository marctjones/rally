#lang racket/base
;; A text to lay out and what is kept of its layout (rally #600): the flow itself and the cache of what was laid out, the styles as it
;; has them, its lines, and what a laid out part of it is made of, a block with its rows. Nothing is laid out here but a line of a string.
(require "../../drawing/font.rkt" "../../drawing/color.rkt" "../../base/text-lib.rkt" "../../drawing/text-layout.rkt" "../../drawing/text-style.rkt" "../../drawing/theme.rkt" "../text-geometry.rkt")
(provide (struct-out text-flow) flow-width-at low-of high-of (struct-out flow-cache) make-flow-cache cache-ref! cache-for! style-of flow-color font-of ink-of
         flow-style-font flow-style-ink (struct-out block) (struct-out piece) (struct-out float) (struct-out floats) (struct-out taken) base-height (struct-out frame) frame-pad (struct-out spot)
         (struct-out seg) (struct-out paint) (struct-out flow-row) (struct-out text-row) (struct-out table-row) (struct-out row-look)
         no-look line-of line-start-of line-end-of lay-plain right-to-left? fill-color)

;; runs memoises what one flow has worked out: a start -> its piece, a range -> its decorations,
;; a source's index -> what it was asked and answered. line: a box of the line last asked about, as (cons start end), or #f.
;; properties: those of a rich text, whose tables are laid out as such; tables: a box of a table-layout for each that was
;; asked about. zoom: what the widths of a table's columns are multiplied by. range: in the flow of a table's cell, which is a flow over the same
;; text, the cell's text as (cons from to); unlettered: the way a paragraph with no letters reads. Both are of all of the text elsewhere: #f and 'ltr.
;; larger-space?: whether between two paragraphs there is the larger of the space after the one and before the other, and not both (rally #531).
;; line-after-table?: whether the empty line that is behind the break of a table with which the text ends shows. Where it doesn't, no caret can
;; stand there, and the table's last row is the last one (rally #583).
;; floats: what stands beside the text, over it or under it (floats, below), or #f where there is nothing; and in the flow of a cell
;; geometry: what the editing commands ask (text-geometry.rkt), which is worked out by modules above this one.
;; carry: a box with what goes over from the flow before (carried.rkt), or #f.
;; starts: a place -> where the pieces that lead to it start (pieces.rkt's walk-start), which a frame asks of the same few places again and again.
;; width: of the rows, or #f where they are as long as their lines. Or a vector of (cons start width), the first at 0, for a text whose sections have
;; paper of different widths (rally #621): each is so wide from the paragraph that starts there on.
(struct text-flow (text theme font ink width sources spacing cache view-size pieces starts ranges line base properties tables range zoom unlettered larger-space? line-after-table? floats geometry carry)
  #:property prop:text-geometry (lambda (f) (text-flow-geometry f)))
(define (flow-width-at f pos)
  (define w (text-flow-width f))
  (cond [(vector? w)
         (let find ([lo 0] [hi (sub1 (vector-length w))])      ; the last one that starts no later
           (cond [(= lo hi) (cdr (vector-ref w lo))]
                 [else (define mid (quotient (+ lo hi 1) 2)) (if (<= (car (vector-ref w mid)) pos) (find mid hi) (find lo (sub1 mid)))]))]
        [else w]))
(define (low-of f) (if (text-flow-range f) (car (text-flow-range f)) 0))
(define (high-of f) (if (text-flow-range f) (cdr (text-flow-range f)) (rope-length (text-flow-text f))))
;; how high a line of the text's own font is
(define (base-height f) (layout-line-height (text-flow-base f)))
;; ---- beside the text --------------------------------------------------------------------------------

;; What stands at a place of its own because of the character at `at` (rally #537): what, a floating (tree/floating.rkt), under its name; from: where the paragraph starts. x: from the left edge of
;; the text to its own. y: from its paragraph's first line down, or its own line's; 0 where it stands by the page. w, h: how large it is.
(struct float (at from name what x y w h))
;; all: every one, as a list in the order of the text; wraps: those that take room, as a vector. The rest is beside.rkt's: reach: how far below its paragraph the furthest of them goes, most, starts-page?
;; and key: as make-floats has them. memo: a piece's start -> what reaches into it; plain: a box of the flow without them.
(struct floats (all wraps reach most starts-page? key memo plain))
;; What such a one takes of a piece's rows: from top to bottom, from the piece's own top, all across from left to right, from the left edge of the text
(struct taken (top bottom left right) #:transparent)

;; ---- the cache --------------------------------------------------------------------------------------

;; Layouts by what was laid out, kept from one flow to the next: an edit makes a new flow, and nearly every piece of
;; it is laid out already. Two generations, so what was not used lately goes.
;; reading: a box with the rich text whose tables were read last, and those tables (read-again), or #f.
;; size: how many a generation is of.
(struct flow-cache ([young #:mutable] [old #:mutable] reading [size #:mutable]))
(define cache-size 400)
(define cache-most 6000)
(define (make-flow-cache [reading (box #f)]) (flow-cache (make-hash) (make-hash) reading cache-size))
;; For n that are asked for again at each edit, as a table's cells are, one of which can make all below it move: with less room than they
;; take, each would push out the one that is asked for next (rally #615).
(define (cache-for! c n)
  (define size (min cache-most (+ cache-size n)))
  (when (> size (flow-cache-size c)) (set-flow-cache-size! c size)))
(define (cache-ref! c key make)
  (define young (flow-cache-young c))
  (or (hash-ref young key #f)
      (let ([v (or (hash-ref (flow-cache-old c) key #f) (make))])
        (when (>= (hash-count young) (flow-cache-size c))
          (set-flow-cache-old! c young)
          (set-flow-cache-young! c (make-hash)))
        (hash-set! (flow-cache-young c) key v)
        v)))

;; ---- styles ---------------------------------------------------------------------------------------

(define (style-of f s) (cond [(not s) plain-text-style] [(symbol? s) (theme-text-style (text-flow-theme f) s)] [else s]))
(define (flow-color f c) (parse-color (if (symbol? c) (theme-color (text-flow-theme f) c) c)))
(define (font-of f st) (text-style-font (text-flow-font f) st))
(define (ink-of f st) (let ([c (text-style-color st)]) (if c (flow-color f c) (text-flow-ink f))))
(define (flow-style-font f s) (font-of f (style-of f s)))
(define (flow-style-ink f s) (ink-of f (style-of f s)))

;; ---- blocks and rows --------------------------------------------------------------------------------

;; What rows come from: a piece of a line, or a table. rows: a vector of them.
(struct block (start end next joined? rows))
;; segs: what is shown, in the text's order. next: the next piece's start, or #f at the end of the text.
;; joined?: the next piece goes on in the same line. shift: where the text's left edge is, before its rows are aligned.
;; prefix-x: where a prefix starts, or for a line that reads from the right (and wraps, so that it has a right edge) ends.
;; prefix-style: of a prefix that is a string. tabs: those that something fills the way of to their stop, each (vector at leader style), at a place
;; in the shown string.
;; box: the paragraph's borders and background (frame), or #f. neighbour?: whether its space above goes by what the paragraph before it says
;; reached: what reached into it from above, as a list of taken; taken: that and what its own paragraph's boxes take; leaves: what goes on into the next piece, as from its top
(struct piece block (first? layout segs paints look shift prefix wrap-prefix prefix-x spots prefix-style tabs box neighbour? reached taken leaves))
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
;; pad-above, pad-below: what of the space before and after is the box's, inside it. cleared: what of the space before is there since the line goes below something that stands
;; beside the text; held?: whether that is its own paragraph's, and so on every page that the line is on. cleared-below: what of the space after is left for the rest of such a one
(struct text-row flow-row (line full-height above aligned space-before space-after pad-above pad-below cleared held? cleared-below) #:transparent)
;; known-height: #f until it is asked for, which lays out the cells of the row
(struct table-row flow-row (layout [known-height #:mutable]))
(struct row-look (style gutter) #:transparent)
(define no-look (row-look plain-text-style '()))

;; ---- lines and letters ------------------------------------------------------------------------------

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

;; A string of one style laid out, which is not of the text or stands for something in it.
(define (lay-plain f s style)
  (define run (styled-run s (flow-style-font f style) (flow-style-ink f style)))
  (cache-ref! (text-flow-cache f) (list 'plain run) (lambda () (lay-out-text (list run)))))
(define (right-to-left? c)
  (define n (char->integer c))
  (and (>= n #x590) (or (<= n #x8FF) (<= #xFB1D n #xFDFF) (<= #xFE70 n #xFEFE) (<= #x10800 n #x10FFF) (<= #x1E800 n #x1EFFF))
       (memq (char-general-category c) '(lo lm)) #t))
;; A cell's 'fill is any value that a program gives a meaning: one that names no colour is not shown.
(define (fill-color f v)
  (cond [(symbol? v) (and (hash-has-key? (theme-colors (text-flow-theme f)) v) (flow-color f v))]
        [(color/c v) (flow-color f v)]
        [else #f]))
