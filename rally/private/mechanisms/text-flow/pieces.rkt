#lang racket/base
;; A piece of a line laid out in its rows: how far it reaches, the margins, the prefixes and the box that its line's looks ask for, and its
;; tabs, spacing and alignment.
(require racket/list "../../base/text-lib.rkt" "../../drawing/text-layout.rkt" "../../drawing/text-style.rkt"
         "../../tree/text-decoration.rkt" racket/lazy-require "flow.rkt" "tables.rkt" "shown.rkt" "beside.rkt" "carried.rkt")
(provide walk-start piece-at prefix-width)

(lazy-require ["../tab-stops.rkt" (tabs-set)])      ; few texts have any
(module compiled-too racket/base (require (for-label (only-in "../tab-stops.rkt"))))      ; by `raco make` (#506)


(define piece-size 1000)
(define cut-size 10000)
;; The start of the line after the break at end, a line's end; #f when no break is there: a cut, or the text's end.
(define (after-break t end)
  (define s (rope-ref-string t end (min (rope-length t) (+ end 2))))
  (cond [(regexp-match? #rx"^\n" s) (add1 end)] [(string=? s "\r\n") (+ end 2)] [else #f]))

;; A line is cut, and goes on in a new row as if another line began that is no paragraph of its own, behind a page break in it (breaks-in) and where it is
;; overlong. No row follows a break at a line's end, but at the text's end one does: the caret goes there.
(define (line-breaks f from to line-end)
  (filter (lambda (p) (or (< p line-end) (= p (rope-length (text-flow-text f))))) (breaks-in f from to)))

;; The cuts of an overlong line: every cut-size characters from its start, moved off the middle of a character.
(define (cut-at t line-start k)
  (define p (+ line-start (* k cut-size)))
  (define from (- p 32))
  (+ from (grapheme-floor (rope-ref-string t from (min (rope-length t) (+ p 32))) 32)))
(define (next-cut f pos)
  (define t (text-flow-text f))
  (define ls (line-start-of f pos)) (define le (line-end-of f pos))
  (define cut
    (let loop ([k (add1 (quotient (- pos ls) cut-size))])
      (and (< (+ ls (* k cut-size)) le)
           (let ([c (cut-at t ls k)]) (if (> c pos) c (loop (add1 k)))))))
  (define breaks (line-breaks f pos (or cut le) le))
  (if (pair? breaks) (car breaks) cut))
(define (last-cut f pos)
  (define t (text-flow-text f))
  (define ls (line-start-of f pos))
  (define cut
    (let loop ([k (quotient (- pos ls) cut-size)])
      (if (= k 0) ls (let ([c (cut-at t ls k)]) (if (<= c pos) c (loop (sub1 k)))))))
  (define breaks (line-breaks f cut pos (line-end-of f pos)))
  (if (pair? breaks) (last breaks) cut))

;; Where the pieces that lead to pos start: the start of its line, or of the line a fold that hides that line's break
;; begins on, or the last cut before pos.
(define (walk-start f pos) (hash-ref! (text-flow-starts f) pos (lambda () (find-walk-start f pos))))
(define (find-walk-start f pos)
  (define t (text-flow-text f))
  ;; behind a table with which the text ends, where that line does not show, the table is what there is
  (define at-end (and (not (text-flow-line-after-table? f)) (> pos 0) (= pos (rope-length t)) (table-over f (sub1 pos))))
  (define table (if (and at-end (nothing-after? f (table-layout-table at-end))) at-end (table-over f pos)))
  (define s (if table (table-from table) (last-cut f pos)))
  (define u (and (not table) (> s (low-of f)) (unit-over f (sub1 s))))
  (cond [(and u (> (unit-to u) s)) (walk-start f (unit-from u))]
        [(and u (char=? (rope-char-ref t (sub1 s)) #\newline)) (walk-start f (unit-from u))]
        [else s]))

(define (piece-at f start)
  (hash-ref! (text-flow-pieces f) start
             (lambda () (or (carried-piece f start) (let ([table (table-over f start)]) (if table (table-layout-block table) (make-piece f start)))))))

;; How far the piece that starts there reaches: its line's end, or a fold's line's end, a cut, or piece-size characters. -> its end, and whether
;; the line, or what a cut leaves of it, ends there
(define (piece-reach f start)
  (define t (text-flow-text f))
  ;; least: the end of a fold it must reach, which may be inside a character or a Windows line break
  (let loop ([least start] [enough (+ start piece-size)])
    (define line (max least (line-end-of f least)))
    ;; a fold may end where its line is cut, or go on into a line that is cut further on
    (define cut (if (and (> least start) (> least (line-start-of f least)) (= (last-cut f least) least)) least (next-cut f least)))
    (define stop (if cut (min cut line) line))
    (define e (max least (if (< enough stop) (grapheme-end t enough) stop)))
    (define over (for/last ([u (in-list (units-in f start (min (add1 e) (rope-length t))))]   ; one may start at the line break
                            #:when (and (<= (unit-from u) e) (> (unit-to u) e) (or (< (unit-from u) e) (= e line))))
                   (unit-to u)))
    (cond [over (loop over (max over enough))]
          [else (values e (>= e stop))])))

;; What is said of a line as a whole, by the decorations at [from, to] of it.
(define (looks-of ds from to)
  (for/list ([d (in-list ds)]
             #:when (and (eq? (decoration-kind d) 'line) (line-look? (decoration-spec d)) (<= from (decoration-from d) to)))
    (decoration-spec d)))
;; Of a piece: what is said of the line at its start holds for every piece of it.
(define (piece-looks f start first? decorations)
  (define line-start (line-start-of f start))
  (append (if first? '() (looks-of (decorations-of f line-start line-start) line-start line-start))
          (looks-of decorations start (line-end-of f start))))
(define (merged-look f looks)
  (if (null? looks) no-look
      (row-look (for/fold ([s plain-text-style]) ([l (in-list looks)]) (merge-text-styles s (style-of f (line-look-style l))))
                (append-map line-look-gutter looks))))
;; The first of the looks that says something: a width or a string, or 0.
(define (first-said looks get) (or (for/first ([l (in-list looks)] #:unless (memv (get l) '(0 ""))) (get l)) 0))

;; What is left free beside a piece's rows, and how wide they are. prefix, wrap-prefix: what stands before the line's first row, and before its
;; others. first-room, wrap-room: how much room each takes. indent-start, indent-end: with what the box takes of them. from-right?: whether the indent and
;; the prefixes are at the right, the side the line starts on, which without a width is the left for every line.
;; full-width: of the text there, or #f. width: of the rows, or #f. shift, prefix-x: as a piece has them.
;; narrowed: how wide the text is taken to be where something stands beside it
(struct margins (prefix wrap-prefix prefix-style first-room wrap-room indent-start indent-end from-right? full-width width shift prefix-x))
(define (margins-of f start looks line-style said direction first? [narrowed #f])
  (define prefix (first-said looks line-look-prefix)) (define wrap-prefix (first-said looks line-look-wrap-prefix))
  (define prefix-style (or (for/first ([l (in-list looks)] #:unless (memv (line-look-prefix l) '(0 ""))) (line-look-prefix-style l)) 'dim))
  (define full-width (or narrowed (flow-width-at f start)))
  (define (inset side) (if said (box-inset f said side) 0))
  (define indent-start (+ (first-said looks line-look-indent-start) (inset 'start)))
  (define indent-end (+ (first-said looks line-look-indent-end) (inset 'end)))
  (define wrap-room
    (cond [(wrap-under? wrap-prefix)
           (define before (prefix-width f prefix prefix-style))
           (define marks (marks-width f (line-start-of f start) (wrap-under-count wrap-prefix) looks line-style direction (+ indent-start before)))
           ;; of a narrow view half at most, so that there is room for the words
           (+ before (if full-width (min marks (max 0 (/ (- full-width indent-start indent-end before) 2))) marks))]
          [else (prefix-width f wrap-prefix prefix-style)]))
  ;; the text after a short prefix, a list's bullet, starts where the other rows do when they are moved in by a width
  (define first-room (cond [(not first?) wrap-room]
                           [(and (string? prefix) (number? wrap-prefix)) (max (prefix-width f prefix prefix-style) wrap-room)]
                           [else (prefix-width f prefix prefix-style)]))
  (define from-right? (and full-width (eq? direction 'rtl)))
  (define start-room (+ indent-start (min first-room wrap-room)))
  (define width (and full-width (max 20 (- full-width start-room indent-end))))
  (margins prefix wrap-prefix prefix-style first-room wrap-room indent-start indent-end from-right? full-width width
           (if from-right? indent-end start-room)
           (if from-right? (+ indent-end width (min first-room wrap-room)) indent-start)))
;; How wide the first count characters of the line that starts at line-start are, as they are shown. at: where its first row starts, for its tabs.
(define (marks-width f line-start count looks line-style direction at)
  (define t (text-flow-text f))
  (define end (grapheme-end t (min (line-end-of f line-start) (+ line-start count))))
  (cond
    [(= end line-start) 0]
    [else
     ;; what is shown beside the first character after them goes with that one
     (define decorations
       (for/list ([d (in-list (decorations-of f line-start end))]
                  #:unless (and (eq? (decoration-kind d) 'widget) (= (decoration-from d) end) (eq? (decoration-side d) 'after)))
         d))
     (define stops (tab-stops-of looks))
     (define-values (_segs runs _paints _spots tab-marks)
       (shown f line-start end decorations line-style (flow-width-at f line-start) #:set-tabs? (and (pair? stops) direction)))
     (define-values (set _stretched? _leaders)
       (if (null? tab-marks) (values runs #t '()) (tabs-set runs (map car tab-marks) stops #f direction at at (tab-apart f))))
     (text-layout-width (lay-out-text set #:direction direction))]))
(define (tab-stops-of looks) (or (for/first ([l (in-list looks)] #:when (pair? (line-look-tab-stops l))) (line-look-tab-stops l)) '()))
(define (tab-apart f) (* 8 (text-layout-width (lay-plain f "\u00A0" #f))))

;; How far the first row starts from where the others do.
(define (margins-hang m) (- (margins-first-room m) (margins-wrap-room m)))

;; The runs with their tabs set, as tabs-set gives them. -> runs, whether they may be stretched, the leader of each tab
(define (with-tabs f runs tab-marks stops direction m)
  (define-values (indent width) (values (margins-indent-start m) (margins-width m)))
  (define-values (first-room wrap-room) (values (margins-first-room m) (margins-wrap-room m)))
  (apply values
         (cache-ref! (text-flow-cache f) (list 'tabs runs stops width direction first-room wrap-room indent)
                     (lambda ()
                       (define-values (set stretched? leaders)
                         (tabs-set runs (map car tab-marks) stops width direction
                                   (+ indent first-room) (+ indent wrap-room) (tab-apart f)))
                       (list set stretched? leaders)))))
(define (lay-runs f runs direction m justify?)
  (define-values (width hang) (values (margins-width m) (margins-hang m)))
  (cache-ref! (text-flow-cache f) (list runs width direction hang justify?)
              (lambda () (lay-out-text runs #:width width #:direction direction #:indent hang #:justify? justify?))))

;; How many of the lines laid out are the piece's rows, and where the next piece starts, or #f at the text's end. The last row of a piece
;; that stops short of its line may not be full: the next piece starts with it. So the last row of a layout, which is not justified, is
;; shown only where the line ends.
(define (rows-kept f segs start end complete? width lines)
  (cond
    [complete? (values (length lines) (cond [(= end (high-of f)) (and (pair? (line-breaks f start end end)) end)] [else (or (after-break (text-flow-text f) end) end)]))]
    [(and width (> (length lines) 1))
     (define-values (p _side) (shown->text segs start (layout-line-from (last lines)) 'after))
     (if (> p start) (values (sub1 (length lines)) p) (values (length lines) end))]
    [else (values (length lines) end)]))

;; How high line ln of a layout is as a row, without the space around it.
(define (line-high f spots looks ln)
  (define base (text-flow-base f))
  (define box? (for/or ([s (in-list spots)]) (and (spot-box? s) (<= (layout-line-from ln) (spot-at s)) (< (spot-at s) (layout-line-to ln)))))
  (define h (max (layout-line-height ln) (if box? (layout-line-height base) 0)))
  (define spacing (or (for/or ([l (in-list looks)]) (line-look-line-spacing l)) (text-flow-spacing f)))
  ;; the spacing is of the text: a tall image is not given a share of its own height
  (values (ceiling (+ h (* (sub1 spacing) (if box? (layout-line-height base) h)))) h))
(define (row-high f spots looks ln) (let-values ([(full _h) (line-high f spots looks ln)]) full))

;; Row i of a piece, which is a line of its layout. to: where in the text the piece's last row ends. said: of its box. over: the space above the first row, of which
;; pad-above is the box's. cleared: how much further down that starts, below something that stands beside the text; held?: whether that is its own paragraph's
(define (make-row f p i lines to looks said align width over pad-above cleared held?)
  (define ln (list-ref lines i))
  (define kept (vector-length (block-rows p)))
  (define (text-at line) (let-values ([(at _side) (shown->text (piece-segs p) (block-start p) (layout-line-from line) 'after)]) at))
  (define-values (full h) (line-high f (piece-spots p) looks ln))
  (define-values (top? bottom?) (values (= i 0) (and (not (block-joined? p)) (= i (sub1 kept)))))
  (define pad-below (if (and said bottom? (not (frame-below? (piece-box p)))) (ceiling (box-inset f said 'bottom)) 0))
  (define before (if top? (+ over cleared) 0))
  ;; in whole pixels, as the rows' heights are
  (define after (+ pad-below (if bottom? (ceiling (first-said looks line-look-space-after)) 0)))
  (text-row p i (if (= i 0) (block-start p) (text-at ln)) (if (= i (sub1 kept)) to (text-at (list-ref lines (add1 i))))
            ln (+ before full after) (+ before (floor (/ (- full h) 2))) (aligned-by align (text-layout-rtl? (piece-layout p)) ln width)
            before after (if top? pad-above 0) pad-below (if top? cleared 0) (and top? held?) 0))

;; A piece's text laid out in rows of one width, x further right than the text's own edge. lines: those of the layout; tabs: as a piece has them.
(struct laid (m x layout lines segs paints spots tabs))
(define (make-piece f start)
  (define-values (end complete?) (piece-reach f start))
  (define first? (or (= start 0) (= start (line-start-of f start))))
  (define decorations (decorations-of f start end))
  (define looks (piece-looks f start first? decorations))
  (define look (merged-look f looks))
  (define said (box-said f looks))
  (define direction (line-direction f start))
  (define align (or (for/first ([l (in-list looks)] #:unless (eq? (line-look-align l) 'start)) (line-look-align l)) 'start))
  (define stops (tab-stops-of looks))
  (define (margins [narrowed #f]) (margins-of f start looks (row-look-style look) said direction first? narrowed))
  (define (lay m x)
    (define width (margins-width m))
    (define-values (segs unset-runs paints spots tab-marks) (shown f start end decorations (row-look-style look) width #:set-tabs? (and (pair? stops) direction)))
    (define-values (runs stretched? leaders)
      (if (null? tab-marks) (values unset-runs #t '()) (with-tabs f unset-runs tab-marks stops direction m)))
    (define layout (lay-runs f runs direction m (and width stretched? (eq? align 'justify))))
    (laid m x layout (text-layout-lines layout) segs paints spots
          (for/list ([t (in-list tab-marks)] [leader (in-list leaders)] #:when leader) (vector (car t) leader (cdr t)))))
  (define above? (and said first? (> start (low-of f)) (in-box? f said (sub1 start))))
  (define neighbour? (above-counts? f start first? looks))
  (define pad-above (if (and said first? (not above?)) (ceiling (box-inset f said 'top)) 0))
  (define over
    (+ pad-above (if first? (max 0 (- (ceiling (first-said looks line-look-space-before)) (if neighbour? (space-after-line f (sub1 start)) 0))) 0)))
  (define beside? (and (text-flow-floats f) #t))
  (define reached (if beside? (taken-into f start piece-at walk-start) '()))
  (define own (if (and beside? first?) (taken-by-own f start over) '()))
  (define those (append reached own))
  (define-values (l cleared most) (if (null? those) (values (lay (margins) 0) 0 #f) (lay-beside f looks those over (margins) margins lay)))
  (define-values (m lines) (values (laid-m l) (laid-lines l)))
  (define width (margins-width m))
  (define-values (kept0 next0) (rows-kept f (laid-segs l) start end complete? width lines))
  ;; where the room changes, the line goes on in another piece
  (define cut (and most (< most kept0) (cut-before (laid-segs l) start lines most kept0)))
  (define-values (kept next) (if cut (values (car cut) (cdr cut)) (values kept0 next0)))
  (define joined? (and next (or cut (not (and complete? (after-break (text-flow-text f) end)))) #t))
  (define (piece-with rows leaves)
    (piece start end next joined? rows first? (laid-layout l) (laid-segs l) (laid-paints l) look (+ (laid-x l) (margins-shift m))
           (margins-prefix m) (margins-wrap-prefix m) (+ (laid-x l) (margins-prefix-x m)) (laid-spots l) (margins-prefix-style m) (laid-tabs l)
           (and said (moved-frame (frame-of f said looks m above? (and next (not joined?) (in-box? f said next))) (laid-x l)))
           neighbour? reached those leaves))
  (define rows (make-vector kept #f))
  (define (fill! p)
    (for ([i (in-range kept)])
      (vector-set! rows i (make-row f p i lines (if (and complete? (not cut)) end next) looks said align width over pad-above cleared (pair? own))))
    p)
  (define p (fill! (piece-with rows '())))
  (define left (if (null? those) '() (taken-after those (inexact->exact (for/sum ([r (in-vector rows)]) (text-row-full-height r))))))
  (cond
    [(null? left) p]
    ;; what comes below it stands no longer beside anything: the row before has the room
    [(or (not next) (table-over f next) (let ([starts-page? (floats-starts-page? (text-flow-floats f))]) (and starts-page? (starts-page? next))))
     (define last-row (vector-ref rows (sub1 kept)))
     (define more (for/fold ([more 0]) ([t (in-list left)]) (max more (taken-bottom t))))
     (vector-set! rows (sub1 kept) (struct-copy text-row last-row [full-height (+ (text-row-full-height last-row) more)] [space-after (+ (text-row-space-after last-row) more)] [cleared-below more]))
     p]
    [else (fill! (piece-with rows left))]))

;; How many rows are above the first change of the room, from the `most`-th on, that leave some of the text for the next piece, and where that starts; or #f for all of them.
(define (cut-before segs start lines most kept)
  (for/or ([i (in-range most kept)])
    (define-values (p _side) (shown->text segs start (layout-line-from (list-ref lines i)) 'after))
    (and (> p start) (cons i p))))

;; Laid out beside what those take: the first row as high up as there is room for it. over: the space above it. usual: the margins of a row with nothing beside it.
;; -> laid, how much further down the first row starts, and how many of the rows have as much room as that one, or #f for all.
(define (lay-beside f looks those over usual margins lay)
  (define whole (margins-full-width usual))
  (define-values (at-left at-right)
    (if (margins-from-right? usual) (values (margins-indent-end usual) (margins-indent-start usual)) (values (margins-indent-start usual) (margins-indent-end usual))))
  (define-values (from to) (values at-left (max (add1 at-left) (- whole at-right))))
  (define (room y high) (free-beside those y high from to))
  (define plain (cons from to))
  (let loop ([cleared 0] [high (max 1 (ceiling (* (text-flow-spacing f) (base-height f))))])
    (define y (+ over cleared))
    (define free (room y high))
    (cond
      [(not free) (loop (- (taken-end those y high) over) high)]
      [else
       (define x (- (car free) from))
       (define l (if (equal? free plain) (lay usual 0) (lay (margins (- whole x (- to (cdr free)))) x)))
       (define heights (for/list ([ln (in-list (laid-lines l))]) (row-high f (laid-spots l) looks ln)))
       (cond
         [(and (> (car heights) high) (not (equal? (room y (car heights)) free))) (loop cleared (car heights))]
         [else
          (values l cleared
                  (let count ([i 1] [y (+ y (car heights))] [more (cdr heights)])
                    (cond [(null? more) #f]
                          [(equal? (room y (car more)) free) (count (add1 i) (+ y (car more)) (cdr more))]
                          [else i])))])])))
(define (moved-frame b x)
  (if (= x 0) b (struct-copy frame b [left (+ x (frame-left b))] [right (and (frame-right b) (+ x (frame-right b)))])))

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
;; The box of a piece whose looks say this. above?, below?: whether the paragraph before, or after, is in it too
(define (frame-of f said looks m above? below?)
  (define-values (at-start at-end) (values (first-said looks line-look-indent-start) (first-said looks line-look-indent-end)))
  (define-values (full-width from-right?) (values (margins-full-width m) (margins-from-right? m)))
  (frame (if from-right? at-end at-start) (and full-width (max 20 (- full-width (if from-right? at-start at-end))))
         (box-lines f said from-right?) (box-ground f said) above? below?))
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
;; Whether the space above a piece goes by the paragraph before it, and the space that this one asks for after itself.
(define (above-counts? f start first? looks)
  (and (text-flow-larger-space? f) first? (> start (low-of f)) (> (first-said looks line-look-space-before) 0) (not (table-at f (sub1 start)))))
(define (space-after-line f pos)
  (define line (line-of f pos))
  (ceiling (first-said (looks-of (decorations-of f (car line) (cdr line)) (car line) (cdr line)) line-look-space-after)))
(define (prefix-width f p style) (if (string? p) (if (string=? p "") 0 (text-layout-width (lay-plain f p style))) p))

;; A paragraph reads the way its first letter does, and every piece of it as the first one. One with no letters, such as a number, reads the way
;; its table does.
(define (line-direction f pos)
  (define ls (line-start-of f pos))
  (define s (rope-ref-string (text-flow-text f) ls (min (line-end-of f pos) (+ ls 200))))
  (or (for/first ([c (in-string s)] #:when (or (char-alphabetic? c) (right-to-left? c))) (if (right-to-left? c) 'rtl 'ltr)) (text-flow-unlettered f)))
