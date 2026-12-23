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
(require "font.rkt" racket/contract/base racket/list racket/match racket/string
         "color.rkt" "geom.rkt" "gfx.rkt" "text-lib.rkt" "text-layout.rkt" "text-style.rkt" "text-decoration.rkt" "theme.rkt")
(define position/c exact-nonnegative-integer?)
(provide
 (contract-out
  [make-text-flow (->* (rope? #:theme theme? #:font font? #:ink color/c)
                       (#:width (or/c #f (>=/c 0)) #:sources (listof decoration-source/c) #:spacing (>=/c 1) #:cache flow-cache?
                        #:view-size (-> inline-view? (values (>=/c 0) (>=/c 0))))
                       text-flow?)]
  [text-flow? (-> any/c boolean?)]
  [text-flow-text (-> text-flow? rope?)]
  [make-flow-cache (-> flow-cache?)]
  [flow-cache? (-> any/c boolean?)]
  [flow-row? (-> any/c boolean?)]
  [flow-row-start (-> flow-row? position/c)]
  [flow-row-end (-> flow-row? position/c)]
  [flow-row-height (-> flow-row? (>=/c 0))]
  [flow-row-space-before (-> flow-row? (>=/c 0))]
  [flow-row-space-after (-> flow-row? (>=/c 0))]
  [flow-row-line-height (-> flow-row? (>=/c 0))]
  [flow-row-first? (-> flow-row? boolean?)]
  [flow-row-last? (-> flow-row? boolean?)]
  [flow-row-baseline (-> flow-row? real?)]
  [flow-row-rtl? (-> flow-row? boolean?)]
  [flow-row-look (-> flow-row? row-look?)]
  [flow-row-shown (-> flow-row? (listof flow-shown?))]
  [struct flow-shown ([content (or/c string? inline-image? inline-view?)] [from position/c] [to position/c] [bounds rect?])]
  [struct row-look ([style text-style?] [gutter (listof gutter-mark?)])]
  [flow-row-at (->* (text-flow? position/c) (affinity/c) flow-row?)]
  [flow-top-row (-> text-flow? exact-nonnegative-integer? flow-row?)]
  [flow-row-after (-> text-flow? flow-row? (or/c #f flow-row?))]
  [flow-row-before (-> text-flow? flow-row? (or/c #f flow-row?))]
  [flow-row-width (-> flow-row? (>=/c 0))]
  [flow-row-left (-> flow-row? real?)]
  [flow-caret-x (->* (text-flow? flow-row? position/c) (affinity/c) real?)]
  [flow-hit (-> text-flow? flow-row? real? (values position/c affinity/c))]
  [flow-spans (-> text-flow? flow-row? position/c position/c (listof (cons/c real? (>=/c 0))))]
  [flow-move (-> text-flow? position/c affinity/c (or/c 'left 'right) (values position/c affinity/c))]
  [flow-step (-> text-flow? position/c (or/c 'back 'forward) position/c)]
  [flow-hidden-range (-> text-flow? position/c position/c (or/c #f (cons/c position/c position/c)))]
  [flow-style-font (-> text-flow? (or/c #f symbol? text-style?) font?)]
  [flow-style-ink (-> text-flow? (or/c #f symbol? text-style?) color/c)]
  [flow-color (-> text-flow? (or/c symbol? color/c) color/c)]
  [draw-flow-row! (->* (gfx? text-flow? flow-row? real? real?) (#:under (-> any)) void?)]
  [draw-flow-text! (-> gfx? text-flow? string? (or/c #f symbol? text-style?) real? real? #:right? boolean? void?)]))

(define piece-size 1000)
(define cut-size 10000)

;; runs memoises what one flow has worked out: a start -> its piece, a range -> its decorations,
;; a source's index -> what it was asked and answered. line: a box of the line last asked about, as (cons start end), or #f.
(struct text-flow (text theme font ink width sources spacing cache view-size pieces ranges line base))
;; Layouts by what was laid out, kept from one flow to the next: an edit makes a new flow, and nearly every piece of
;; it is laid out already. Two generations, so what was not used lately goes.
(struct flow-cache ([young #:mutable] [old #:mutable]))
(define (make-flow-cache) (flow-cache (make-hash) (make-hash)))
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
                        #:view-size [view-size (lambda (v) (values 16 16))])
  (define plain (car (text-layout-lines (cache-ref! cache (list 'plain font)
                                                    (lambda () (lay-out-text (list (styled-run "Xg" font "black"))))))))
  (text-flow text theme font ink width sources spacing cache view-size (make-hasheqv) (make-hash) (box #f) plain))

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
(define (units-in f from to)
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

;; The unit that holds the character at pos, or #f.
(define (unit-over f pos)
  (for/first ([u (in-list (units-in f pos (min (add1 pos) (rope-length (text-flow-text f)))))]
              #:when (and (<= (vector-ref u 0) pos) (< pos (vector-ref u 1))))
    u))
;; The unit that hides a line break in [from, to), as (cons from to): the fold that keeps two lines on one row.
(define (flow-hidden-range f from to)
  (for/first ([u (in-list (units-in f from to))] #:when (and (< (vector-ref u 0) to) (> (vector-ref u 1) from)))
    (cons (vector-ref u 0) (vector-ref u 1))))

;; ---- pieces ---------------------------------------------------------------------------------------

;; segs: what is shown, in the text's order. next: the next piece's start, or #f at the end of the text.
;; joined?: the next piece goes on in the same line. shift: where the text's left edge is, before its rows are aligned.
;; prefix-x: where a prefix starts, or for a line that reads from the right (and wraps, so that it has a right edge) ends.
(struct piece (start end next joined? first? layout segs paints rows look shift prefix wrap-prefix prefix-x spots))
;; content shown that is not in the text, for [from, to] of it: its characters [at, end) in the shown string, and for an
;; image or an element (box?) its size, from its baseline up and down
(struct spot (content from to at end box? width ascent height) #:transparent)
(struct seg (kind from to shown-from shown-to) #:transparent)
;; what is painted with a run and is not its glyphs: a background, a line under it or through it
(struct paint (from to style ink) #:transparent)
;; height: all of it, with the space before and after the line in it. above: from its top to that of its letters' line.
;; aligned: how far its line's alignment moves it, to the left when negative
(struct flow-row (piece index line start end height above aligned space-before space-after) #:transparent)
(define (flow-row-line-height r) (- (flow-row-height r) (flow-row-space-before r) (flow-row-space-after r)))
;; where the layout's left edge is for this row: whatever turns a place of the layout into one of the row adds it
(define (row-shift r) (+ (piece-shift (flow-row-piece r)) (flow-row-aligned r)))
(struct row-look (style gutter) #:transparent)
(define no-look (row-look plain-text-style '()))
(define (flow-row-first? r) (and (piece-first? (flow-row-piece r)) (= 0 (flow-row-index r))))
(define (flow-row-last? r)
  (define p (flow-row-piece r))
  (and (not (piece-joined? p)) (= (flow-row-index r) (sub1 (vector-length (piece-rows p))))))
;; how far below the row's top its letters stand
(define (flow-row-baseline r)
  (define ln (flow-row-line r))
  (+ (flow-row-above r) (- (layout-line-baseline ln) (layout-line-top ln))))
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
     (define found (cons (rope-line->offset t n) (rope-line-end t n)))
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
  (define s (last-cut f pos))
  (define u (and (> s 0) (unit-over f (sub1 s))))
  (cond [(and u (> (vector-ref u 1) s)) (walk-start f (vector-ref u 0))]
        [(and u (char=? (rope-char-ref t (sub1 s)) #\newline)) (walk-start f (vector-ref u 0))]
        [else s]))

(define (piece-at f start) (hash-ref! (text-flow-pieces f) start (lambda () (make-piece f start))))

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
  (define align (or (for/first ([l (in-list looks)] #:unless (eq? (line-look-align l) 'start)) (line-look-align l)) 'start))
  ;; in whole pixels, as the rows' heights are
  (define (space get) (ceiling (widest get)))
  (define w2 (prefix-width f wrap-prefix))
  ;; the text after a short prefix, a list's bullet, starts where the other rows do when they are moved in by a width
  (define w1 (cond [(not first?) w2]
                   [(and (string? prefix) (number? wrap-prefix)) (max (prefix-width f prefix) w2)]
                   [else (prefix-width f prefix)]))
  (define indent-start (widest line-look-indent-start)) (define indent-end (widest line-look-indent-end))
  (define direction (line-direction f start))
  (define full-width (text-flow-width f))
  ;; the indent and the prefixes are at the side the line starts on, which without a width is the left for every line
  (define from-right? (and full-width (eq? direction 'rtl)))
  (define start-room (+ indent-start (min w1 w2)))
  (define shift (if from-right? indent-end start-room))
  (define width (and full-width (max 20 (- full-width start-room indent-end))))
  (define prefix-x (if from-right? (+ indent-end width (min w1 w2)) indent-start))
  (define-values (segs runs paints spots) (shown f start end decorations (row-look-style look) width))
  (define key (list runs width direction (- w1 w2)))
  (define layout (cache-ref! (text-flow-cache f) key
                             (lambda () (lay-out-text runs #:width width #:direction direction #:indent (- w1 w2)))))
  (define lines (text-layout-lines layout))
  ;; the last row of a piece that stops short of its line may not be full: the next piece starts with it
  (define-values (kept next)
    (cond
      [complete? (values (length lines) (cond [(= end (rope-length t)) #f] [else (or (after-break t end) end)]))]
      [(and width (> (length lines) 1))
       (define-values (p _side) (shown->text segs start (layout-line-from (last lines)) 'after))
       (if (> p start) (values (sub1 (length lines)) p) (values (length lines) end))]
      [else (values (length lines) end)]))
  (define base (text-flow-base f))
  (define joined? (and next (not (and complete? (after-break t end) #t))))
  (define rtl? (text-layout-rtl? layout))
  (define rows
    (for/vector ([ln (in-list lines)] [i (in-range kept)])
      (define-values (a _a) (if (= i 0) (values start 'after) (shown->text segs start (layout-line-from ln) 'after)))
      (define-values (b _b) (cond [(= i (sub1 kept)) (values (if complete? end next) 'before)]
                                  [else (shown->text segs start (layout-line-from (list-ref lines (add1 i))) 'after)]))
      (define box? (for/or ([s (in-list spots)]) (and (spot-box? s) (<= (layout-line-from ln) (spot-at s)) (< (spot-at s) (layout-line-to ln)))))
      (define h (max (layout-line-height ln) (if (or box? (= (layout-line-from ln) (layout-line-to ln))) (layout-line-height base) 0)))
      ;; the spacing is of the text: a tall image is not given a share of its own height
      (define full (ceiling (+ h (* (sub1 (text-flow-spacing f)) (if box? (layout-line-height base) h)))))
      (define before (if (and first? (= i 0)) (space line-look-space-before) 0))
      (define after (if (and (not joined?) (= i (sub1 kept))) (space line-look-space-after) 0))
      (list i ln a b (+ before full after) (+ before (floor (/ (- full h) 2))) (aligned-by align rtl? ln width) before after)))
  (define p (piece start end next joined? first? layout segs paints (make-vector kept #f) look shift
                   prefix wrap-prefix prefix-x spots))
  (for ([r (in-vector rows)]) (vector-set! (piece-rows p) (car r) (apply flow-row p r)))
  p)
;; How far a row moves from where the layout has it, which is at the start of its width: the left, or for a line that reads
;; from the right the right. With no width there is no other edge to go to, and a row wider than its width stays.
(define (aligned-by align rtl? ln width)
  (define free (if width (max 0 (if rtl? (layout-line-x ln) (- width (layout-line-x ln) (layout-line-width ln)))) 0))
  (define by (case align [(center) (/ free 2)] [(end) free] [else 0]))
  (if rtl? (- by) by))
(define (grapheme-end t p)
  (define from (max 0 (- p 32)))
  (+ from (grapheme-floor (rope-ref-string t from (min (rope-length t) (+ p 32))) (- p from))))
(define (prefix-width f p) (if (string? p) (if (string=? p "") 0 (text-layout-width (lay-plain f p 'dim))) p))
(define (lay-plain f s style)
  (define run (styled-run s (flow-style-font f style) (flow-style-ink f style)))
  (cache-ref! (text-flow-cache f) (list 'plain run) (lambda () (lay-out-text (list run)))))

;; A paragraph reads the way its first letter does, and every piece of it as the first one.
(define (line-direction f pos)
  (define ls (line-start-of f pos))
  (define s (rope-ref-string (text-flow-text f) ls (min (line-end-of f pos) (+ ls 200))))
  (or (for/first ([c (in-string s)] #:when (or (char-alphabetic? c) (right-to-left? c))) (if (right-to-left? c) 'rtl 'ltr)) 'ltr))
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

;; -> segments, styled runs (at least one), paints and spots, for the text in [start, end], in rows of width.
(define (shown f start end decorations line-style width)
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
  (define segs '()) (define runs '()) (define paints '()) (define spots '()) (define at 0)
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
          (reverse spots)))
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

(define (row-of-line p i) (vector-ref (piece-rows p) (max 0 (min i (sub1 (vector-length (piece-rows p)))))))
(define (line-index p y) (or (for/first ([ln (in-list (text-layout-lines (piece-layout p)))] [i (in-naturals)]
                                         #:when (< y (+ (layout-line-top ln) (layout-line-height ln)))) i) 0))

(define (flow-row-at f pos0 [affinity 'after])
  (define pos (min pos0 (rope-length (text-flow-text f))))
  (define p
    (let loop ([p (piece-at f (walk-start f pos))])
      (define next (piece-next p))
      (if (and next (or (> pos next) (and (= pos next) (or (eq? affinity 'after) (not (piece-joined? p))))))
          (loop (piece-at f next))
          p)))
  (define rows (piece-rows p))
  (or (for/last ([r (in-vector rows)] #:when (if (eq? affinity 'after) (<= (flow-row-start r) pos) (< (flow-row-start r) pos))) r)
      (vector-ref rows 0)))

;; The first of the rows that start at pos's row's start: what a view that starts there shows first. A row of nothing
;; but hints starts where the next one does.
(define (flow-top-row f pos)
  (let loop ([r (flow-row-at f pos)])
    (define b (flow-row-before f r))
    (if (and b (= (flow-row-start b) (flow-row-start r))) (loop b) r)))

(define (flow-row-after f r)
  (define p (flow-row-piece r)) (define i (add1 (flow-row-index r)))
  (cond [(< i (vector-length (piece-rows p))) (vector-ref (piece-rows p) i)]
        [(piece-next p) => (lambda (n) (vector-ref (piece-rows (piece-at f n)) 0))]
        [else #f]))
(define (flow-row-before f r)
  (define p (flow-row-piece r)) (define i (sub1 (flow-row-index r)))
  (define start (piece-start p))
  (cond
    [(>= i 0) (vector-ref (piece-rows p) i)]
    [(= start 0) #f]
    [else
     (define first (walk-start f (sub1 start)))
     (let loop ([q (piece-at f first)])
       (if (and (piece-next q) (< (piece-next q) start)) (loop (piece-at f (piece-next q))) (row-of-line q (vector-length (piece-rows q)))))]))

;; Where a row's letters end on the right, and where they start on the left; for a row of none, where its caret is.
(define (flow-row-width r)
  (define ln (flow-row-line r))
  (define cs (layout-line-clusters ln))
  (define n (vector-length cs))
  (max 0 (+ (row-shift r)
            (if (= n 0) (layout-line-x ln) (let ([c (vector-ref cs (sub1 n))]) (+ (cluster-x c) (cluster-w c)))))))
(define (flow-row-left r)
  (define ln (flow-row-line r))
  (define cs (layout-line-clusters ln))
  (+ (row-shift r) (if (= (vector-length cs) 0) (layout-line-x ln) (cluster-x (vector-ref cs 0)))))

;; The caret's x on row r. A position another row shows is taken to the nearer end of this one.
(define (flow-caret-x f r pos [affinity 'after])
  (define p (flow-row-piece r))
  (define ln (flow-row-line r))
  (define at (max (flow-row-start r) (min pos (flow-row-end r))))
  (define (place side)   ; as shown: hidden text at a row's edge is shown at the edge, not on the next row
    (max (layout-line-from ln) (min (layout-line-to ln) (text->shown (piece-segs p) (piece-start p) at side))))
  (define first? (= (flow-row-index r) 0)) (define last? (= (add1 (flow-row-index r)) (vector-length (piece-rows p))))
  (define wanted (cond [(and (= at (flow-row-start r)) (not first?)) 'after]
                       [(and (= at (flow-row-end r)) (not last?)) 'before]
                       [else affinity]))
  (define shown (place wanted))
  (define side (cond [(and (= shown (layout-line-from ln)) (not first?)) 'after]
                     [(and (= shown (layout-line-to ln)) (not last?)) 'before]
                     [else wanted]))
  (+ (row-shift r) (rect-x (text-layout-caret (piece-layout p) shown side))))

(define (flow-hit f r x)
  (define p (flow-row-piece r)) (define ln (flow-row-line r))
  (define-values (at side) (text-layout-hit (piece-layout p) (- x (row-shift r)) (+ (layout-line-top ln) 0.5)))
  (define-values (pos s) (shown->text (piece-segs p) (piece-start p) at side))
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
      (shown-spans p r (text->shown (piece-segs p) (piece-start p) a 'after) (text->shown (piece-segs p) (piece-start p) b 'before))
      '()))
(define (shown-spans p r a b)
  (define ln (flow-row-line r))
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
  (define p (flow-row-piece r)) (define ln (flow-row-line r))
  (for/list ([s (in-list (piece-spots p))] #:when (and (<= (layout-line-from ln) (spot-at s)) (< (spot-at s) (layout-line-to ln))))
    (define spans (shown-spans p r (spot-at s) (spot-end s)))
    (define x (if (null? spans) 0 (apply min (map car spans))))
    (define right (if (null? spans) 0 (apply max (map (lambda (sp) (+ (car sp) (cdr sp))) spans))))
    (flow-shown (spot-content s) (spot-from s) (spot-to s)
                (if (spot-box? s)
                    (rect x (- (flow-row-baseline r) (spot-ascent s)) (spot-width s) (spot-height s))
                    (rect x (flow-row-space-before r) (- right x) (flow-row-line-height r))))))

;; ---- the caret's steps ------------------------------------------------------------------------------

;; One character on in reading order. Something shown in place of text is one step; what is hidden is none, so the
;; step goes on to the next character that shows.
(define (flow-step f pos dir)
  (define t (text-flow-text f)) (define len (rope-length t))
  (define forward? (eq? dir 'forward))
  (let loop ([pos pos])
    (cond
      [(if forward? (>= pos len) (<= pos 0)) (if forward? len 0)]
      [else
       (define u (unit-over f (if forward? pos (sub1 pos))))
       (cond
         [(and u (visible-unit? u)) (vector-ref u (if forward? 1 0))]
         [u (loop (vector-ref u (if forward? 1 0)))]
         [else
          (define from (max 0 (- pos 64))) (define to (min len (+ pos 64)))
          (define s (rope-ref-string t from to))
          (+ from (if forward? (grapheme-next s (- pos from)) (grapheme-previous s (- pos from))))])])))
(define (visible-unit? u) (visible? (vector-ref u 2)))

;; One character left or right as drawn. At a line's end it goes on, in reading order, to the next line.
(define (flow-move f pos affinity dir)
  (define r (flow-row-at f pos affinity))
  (define p (flow-row-piece r))
  (define l (piece-layout p)) (define segs (piece-segs p)) (define start (piece-start p))
  (define forward? (eq? (eq? dir 'right) (not (text-layout-rtl? l))))
  (define limit (layout-line-to (flow-row-line (row-of-line p (vector-length (piece-rows p))))))
  (define x (flow-caret-x f r pos affinity))
  ;; A place of the text beside a hint may be drawn on its other side where directions meet, so a step counts only when
  ;; it is on the way as drawn: further along the row, or on a later one.
  (define (on-the-way? q s)
    (define r* (flow-row-at f q s))
    (define x* (flow-caret-x f r* q s))
    (cond [(eq? r r*) (if (eq? dir 'right) (> x* (+ x 0.01)) (< x* (- x 0.01)))]
          [(eq? p (flow-row-piece r*)) (eq? forward? (> (flow-row-index r*) (flow-row-index r)))]
          [else (eq? forward? (> (piece-start (flow-row-piece r*)) start))]))
  ;; not inside something that is one step, nor only past something the text does not hold
  (define (good? at side)
    (and (not (for/or ([s (in-list segs)]) (and (not (eq? (seg-kind s) 'text)) (< (seg-shown-from s) at) (< at (seg-shown-to s)))))
         (let-values ([(q s) (shown->text segs start at side)])
           (and (not (= q pos)) (on-the-way? q s)))))
  (define at (text->shown segs start pos affinity))
  (define-values (at* side*) (text-layout-step l at affinity dir good?))
  (if (or (and (= at at*) (eq? affinity side*)) (and (piece-joined? p) (> at* limit)))
      (leave f p pos affinity dir forward?)
      (shown->text segs start at* side*)))
;; Off the end of a piece: into the next or the last one, or over the line break.
(define (leave f p pos affinity dir forward?)
  (cond
    [forward?
     (cond [(not (piece-next p)) (values pos affinity)]
           [(and (piece-joined? p) (not (= pos (piece-next p)))) (values (piece-next p) 'after)]
           [(piece-joined? p) (if (eq? affinity 'before) (flow-move f pos 'after dir) (values pos affinity))]
           [else (values (piece-next p) 'after)])]
    [(= (piece-start p) 0) (values pos affinity)]
    [(char=? (rope-char-ref (text-flow-text f) (sub1 (piece-start p))) #\newline) (values (line-end-of f (sub1 (piece-start p))) 'before)]
    [(eq? affinity 'after) (flow-move f pos 'before dir)]
    [else (values pos affinity)]))

;; ---- drawing --------------------------------------------------------------------------------------

;; The row's text at x, y (its top left corner), its marks' backgrounds under it and lines over it.
;; under: called between the two, to draw what lies under the text and over the backgrounds: the selection.
(define (draw-flow-row! g f r x y #:under [under void])
  (define p (flow-row-piece r)) (define ln (flow-row-line r))
  (define h (flow-row-line-height r)) (define line-y (+ y (flow-row-space-before r)))
  (define top (+ y (flow-row-above r)))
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
  (define prefix (if (flow-row-first? r) (piece-prefix p) (piece-wrap-prefix p)))
  ;; it goes with the letters it stands before
  (when (and (string? prefix) (not (string=? prefix "")))
    (draw-flow-text! g f prefix 'dim (+ x (piece-prefix-x p) (flow-row-aligned r)) baseline
                     #:right? (and (flow-row-rtl? r) (text-flow-width f) #t)))
  (draw-text-layout-line! g (piece-layout p) (flow-row-index r) (+ x (row-shift r)) top)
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
