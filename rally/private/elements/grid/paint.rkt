#lang racket/base
;; How a grid looks.
(require racket/lazy-require racket/list "../../base/geom.rkt" "../../drawing/gfx.rkt" (submod "../../drawing/gfx.rkt" recording) "../../drawing/path.rkt" "../../tree/element.rkt" (only-in "../../tree/action.rkt" perform) "../../mechanisms/grid-source.rkt"
         "../../base/row-scroll.rkt" "../../paint-kit/scroll-bar.rkt" (only-in "../../base/words.rkt" word)
         (only-in "../../drawing/color.rkt" color-with-alpha rgba?) "../../drawing/text-style.rkt"
         (only-in "../../drawing/theme.rkt" theme-metrics theme-color) "../../runtime/element-services.rkt"
         (only-in "../../drawing/look.rkt" text-size fit-text draw-label!) "../../paint-kit/base.rkt" "state.rkt" "table.rkt" "merges.rkt"
         "styled.rkt" "heights.rkt" "geometry.rkt" "scroll.rkt" "selection.rkt" "editing.rkt" "editor.rkt" "drag.rkt" "headings.rkt" "../sorting.rkt" "../../drawing/icon.rkt")
;; few grids have either, so they load when one first does; and `raco make` compiles them too (#506)
(lazy-require ["overflow.rkt" (row-runs)] ["borders.rkt" (paint-borders!)])
(module compiled-too racket/base (require (for-label (only-in "overflow.rkt") (only-in "borders.rkt"))))
(provide paint-view)

(define (paint-view el g w h)
  (follow! el)
  (parameterize ([settled-bars (bars el)])
    (define bg (look-ref (element-look el) 'background))
    (when bg (fill-rect! g bg 0 0 w h))
    (call-with-clip g (view-x el) 0 (view-w el) h
      (lambda ()
        (parameterize ([settled-rows (rows-shown el)])
          (parameterize ([settled-merges (merges-shown el)])
            (call-with-translation g (view-x el) 0 (lambda () (paint-grid el g (view-w el) h)))))))
    (paint-bars el g w h)))
;; What the parts of a painting all need, reckoned once for each, as each of them takes some work: the view's width and height, the
;; gutter's width, where the headings end, where the rows and the columns that scroll start, and the columns in view, those that scroll and
;; the frozen ones.
(struct plan (w h gutter heading top left columns frozen-columns) #:authentic)
;; The cells and the headings, in the view's coordinates; w is its width.
(define (paint-grid el g w h)
  (define looks (looks-of el))
  (define-values (frozen-cols cols) (partition (lambda (p) (< (car p) (frozen-columns el))) (shown-columns el)))
  (define gw (gutter-w el))
  (define pl (plan w h gw (heading-h el) (body-top el) (+ gw (columns-before el (frozen-columns el))) cols frozen-cols))
  (define sel (grid-view-selection el))
  (define range (and sel (selected-range el sel)))
  (define e (edit el))
  (paint-cells el g pl looks range e)
  (when (and sel (not e)) (paint-active-cell el g pl looks sel))
  (when e
    (define cr (editor-rect el e))
    (when cr (call-in-cells el g pl (draft-row e) (draft-column e) (lambda () (paint-editor! el g cr e (hash-ref looks 'editor)))))
    (when (and cr (draft-problem e)) (paint-problem el g pl looks cr (draft-problem e))))
  (when (headings? el) (paint-headings el g pl looks range))
  (paint-cells-drop el g w h)
  (when (and (zero? (nrows el)) (property el 'empty))
    (define gw (plan-gutter pl))
    (paint-text g (property el 'empty) gw (plan-heading pl) (- w gw) (row-h el) (font-of looks) (heading-ink looks) 'start)))

;; What is wrong with the text in the editor, in a box below the cell, or above it where there is no room below.
(define (paint-problem el g pl looks cr message)
  (define font (font-of looks)) (define (color role) (theme-color (element-theme el) role))
  (define-values (tw th) (text-size message font))
  (define w (min (+ (ceiling tw) (* 2 pad)) (- (plan-w pl) 4))) (define h (+ (ceiling th) 8))
  (define x (max 2 (min (rect-x cr) (- (plan-w pl) w 2))))
  (define below (+ (rect-y cr) (rect-h cr) 2))
  (define y (if (<= (+ below h) (plan-h pl)) below (- (rect-y cr) h 2)))
  (fill-rounded-rect! g (color 'surface) x y w h 4)
  (stroke-rounded-rect! g (color 'error) 1 x y w h 4)
  (paint-text g message x y w h font (color 'error) 'start))

;; The looks of the grid's parts, by name, 'look its own; and what follows from them.
(define (looks-of el)
  (for/hasheq ([part (in-list '(look gridline heading heading-selected header row-header section selected active editor))])
    (values part (if (eq? part 'look) (element-look el) (element-look el part)))))
(define (font-of looks) (look-ref (hash-ref looks 'look) 'font))
(define (ink-of looks) (look-ref (hash-ref looks 'look) 'foreground))
(define (line-of-cells looks) (look-ref (hash-ref looks 'gridline) 'border (look-ref (hash-ref looks 'look) 'border)))
(define (heading-ink looks) (look-ref (hash-ref looks 'heading) 'foreground (ink-of looks)))

;; t on one line in a box, as much of it as there is room for
(define (paint-text g t x y w h font ink align)
  (define shown (fit-text (display-text t) (max 0 (- w (* 2 pad))) font))
  (define-values (tw th) (text-size shown font))
  (define tx (case align
               [(end) (- (+ x w) pad tw)]
               [(center) (+ x (floor (/ (- w tw) 2)))]
               [else (+ x pad)]))
  (draw-label! g shown (floor tx) (+ y (floor (/ (- h th) 2))) font ink))
;; What scrolls is cut where it goes under what does not: the headings, and the frozen rows and columns. draw draws a part of the cell r c.
;; out: how far over the edges of that part it may go.
(define (call-in-cells el g pl r c draw #:out [out 0])
  (define left? (< c (frozen-columns el)))
  (define x (if left? (plan-gutter pl) (plan-left pl)))
  (define frozen? (< r (frozen el)))
  (define y (if frozen? (plan-heading pl) (plan-top pl)))
  (call-with-clip g (- x out) (- y out) (+ (max 0 (- (if left? (min (plan-left pl) (plan-w pl)) (plan-w pl)) x)) (* 2 out))
                  (+ (max 0 (- (if frozen? (plan-top pl) (plan-h pl)) y)) (* 2 out)) draw))
(define (frozen-and-body el) (partition (lambda (p) (< (placed-row-index p) (frozen el))) (rows-shown el)))

;; The cells in view, and the lines beside the frozen rows and columns.
(define (paint-cells el g pl looks range e)
  (define-values (frozen-rows body-rows) (frozen-and-body el))
  (when (gfx-marking g) (mark-table! el g pl (map placed-row-index (append frozen-rows body-rows))))
  (define merges (merges-shown el))
  (define any? (positive? (hash-count merges)))
  (define styled? (styles? el))                ; without styles no text can go on over other cells
  (define marks '())                           ; the marks of the cells of a row, drawn over its texts
  (define (mark! m x y w) (set! marks (cons (vector m x y w) marks)))
  ;; The rows as they were painted last. One whose cells are the same is not painted again (rally #644), but drawn from its list, wherever it is
  ;; now. What all rows go by is told once; where it is another, as when the grid is scrolled sideways, nothing is looked up or kept, which has its cost.
  (define shared (list (gfx-marking g) looks (element-theme el) (gfx-backing-scale g) (plan-w pl)
                       (for/list ([p (in-list (append (plan-frozen-columns pl) (plan-columns pl)))]) (cons p (col-w el (car p))))))
  (define before (or (grid-state-painted-rows (state el)) '(#f)))
  (define keeps? (equal? (car before) shared))
  (define rows (make-hasheqv))
  (define with-borders '())                    ; the cells that have one, which are drawn over all the cells
  (for* ([rs (in-list (list body-rows frozen-rows))] #:when (pair? rs) [cs (in-list (list (plan-columns pl) (plan-frozen-columns pl)))] #:when (pair? cs))
    (define-values (first-row first-column) (values (placed-row-index (car rs)) (caar cs)))
    (define drawn (make-hasheq))               ; the merged cells, each of which is drawn where the first of its cells is
    ;; The row's cells, their texts that go over an edge and their marks, with the row's top at 0. -> where what was drawn ends, above and below
    (define (paint-row g placed runs)
      (define r (placed-row-index placed)) (define y (placed-row-y placed)) (define height (placed-row-height placed))
      (define-values (top bottom)
        (for/fold ([top 0] [bottom height]) ([p (in-list cs)])
          (define c (car p))
          (define m (and any? (merge-of (hash-ref merges r '()) r c)))
          (cond
            [(not m)
             (define-values (x w) (values (cdr p) (col-w el c)))
             (define border (paint-cell el g looks range e runs mark! r c x 0 w height))
             (when border
               (set! with-borders (cons (bordered border (cons first-row first-column) r c x y w height (list (cons x w)) (list (cons y height)))
                                        with-borders)))
             (values top bottom)]
            [(hash-ref drawn m #f) (values top bottom)]
            [else
             (hash-set! drawn m #t)
             (define-values (r c) (values (grid-range-top m) (grid-range-left m)))
             (define b (merge-rect el m first-row first-column)) (define at (- (rect-y b) y))
             (define border (paint-cell el g looks range e '() mark! r c (rect-x b) at (rect-w b) (rect-h b)))
             (when border
               (set! with-borders
                     (cons (bordered border (cons first-row first-column) r c (rect-x b) (rect-y b) (rect-w b) (rect-h b)
                                     (for/list ([p (in-list cs)] #:when (<= c (car p) (grid-range-right m))) (cons (cdr p) (col-w el (car p))))
                                     (for/list ([p (in-list rs)] #:when (<= r (placed-row-index p) (grid-range-bottom m))) (cons (placed-row-y p) (placed-row-height p))))
                           with-borders)))
             (values (min top at) (max bottom (+ at (rect-h b))))])))
      (for ([one (in-list runs)])
        (paint-run el g looks range one r 0 height))
      (for ([m (in-list marks)]) (paint-mark el g (vector-ref m 0) (vector-ref m 1) (vector-ref m 2) (vector-ref m 3)))
      (set! marks '())
      (values top bottom))
    (call-in-cells el g pl first-row first-column
      (lambda ()
        (for ([placed (in-list rs)])
          (define r (placed-row-index placed)) (define y (placed-row-y placed))
          (define draft? (and e (= r (draft-row e))))
          (define runs (if styled? (row-runs el r cs (and draft? (draft-column e))) '()))
          (define (painted)
            (define own (recording-gfx g))
            (define-values (top bottom) (paint-row own placed runs))
            (values (recorded own) top bottom))
          (define-values (ops top bottom)
            (cond
              [(and keeps? (null? runs) (not draft?) (or (not any?) (null? (hash-ref merges r '()))) (row-content el r cs range))
               => (lambda (content)
                    (define height (placed-row-height placed))
                    (define key (cons height content))
                    (define id (+ (* 2 r) (if (< first-column (frozen-columns el)) 1 0)))
                    (define was (hash-ref (cdr before) id #f))
                    (define kept (if (and was (equal? (car was) key)) was (let-values ([(ops _top _bottom) (painted)]) (cons key ops))))
                    (hash-set! rows id kept)
                    (values (cdr kept) 0 height))]
              [else (painted)]))
          ;; each row in a clip of its own, so that only the rows that changed are painted again (#:damage-differences?), with room for
          ;; letters that are higher than their row
          (define spill (ceiling (/ (placed-row-height placed) 2)))
          (define from (floor (- (+ y top) spill)))
          (call-with-clip g 0 from (plan-w pl) (- (ceiling (+ y bottom spill)) from) (lambda () (draw-list! g ops 0 y)))))))
  (set-grid-state-painted-rows! (state el) (cons shared rows))
  (define line (line-of-cells looks))
  (define edge (and line (look-ref (hash-ref looks 'heading) 'border line)))
  (define gw (plan-gutter pl))
  (when (and edge (positive? (frozen el)))
    (fill-rect! g edge gw (- (plan-top pl) 1) (- (plan-w pl) gw) 1))
  (when (and edge (positive? (frozen-columns el)))
    (fill-rect! g edge (- (plan-left pl) 1) (plan-heading pl) 1 (- (plan-h pl) (plan-heading pl))))
  (when (pair? with-borders)
    (paint-borders! g (reverse with-borders)
                    ;; one pixel further, as that is where the line at the part's own edge is
                    (lambda (part draw) (call-in-cells el g pl (car part) (cdr part) draw #:out 1))
                    (lambda (line) (or (cell-line-width line) (hash-ref (theme-metrics (element-theme el)) 'border-width 1)))
                    (lambda (line) (cell-color el (or (cell-line-color line) 'text)))
                    (lambda (b x y w h) (paint-ground el g looks range (bordered-row b) (bordered-column b) x y w h)))))
;; All that the painting of row r goes by beside its place and what holds for every row, to be compared; or #f for one that has to be painted each
;; time: the line for a new row, and one with a border, which is painted over other rows, or with a program's drawing, which may go by anything.
(define (row-content el r cs range)
  (define s (src el))
  (and (not (new-row? el r))
       (let ([cells (for/list ([p (in-list cs)])
                      (define c (car p))
                      (define st (grid-source-cell-style s r c))
                      #:break (or (and st (cell-style-border st)) (grid-source-cell-drawing s r c))
                      (vector (string->immutable-string (grid-source-cell s r c)) (grid-source-cell-kind s r c) (grid-source-align s r c) st))])
         (and (= (length cells) (length cs))
              (cons (and range (<= (grid-range-top range) r (grid-range-bottom range)) (cons (grid-range-left range) (grid-range-right range)))
                    cells)))))
;; The triangle at the end of a cell's upper edge. It loads what a tooltip for it needs of the grid: a point in a marked cell gives the mark's text.
(define mark-size 7)
(define mark-path (path '((move 0 0) (line 7 0) (line 7 7) (close))))
(define (paint-mark el g m x y w)
  (define size (min mark-size w))
  (unless (element-datum el 'tooltip-at #f) (hash-set! (element-data el) 'tooltip-at (lambda (x y) (mark-text-at el x y))))
  (fill-path! g (cell-color el (or (cell-mark-color m) 'accent)) mark-path (+ x (- w size 1)) y))
(define (mark-text-at el x y)
  (define-values (what r c) (if (on-bar? el (- x (view-x el)) y) (values #f #f #f) (hit el (- x (view-x el)) y)))
  (define m (and (eq? what 'cell) (merged el r c)))
  (define st (and (eq? what 'cell) (if m (style-at el (grid-range-top m) (grid-range-left m)) (style-at el r c))))
  (define mark (and st (cell-style-mark st)))
  (and mark (cell-mark-text mark)))
;; (r, c) in its box, which for a merged one is all of it. runs: the texts of its row that go over their cell's edge, which are drawn
;; after the cells. mark!: called with the cell's mark, if it has one, and where the cell is. -> the cell's border, or #f
(define (paint-cell el g looks range e runs mark! r c x y cw rh)
  (define new? (new-row? el r))
  (define lines (hash-ref looks 'gridline))
  (define kl (kind-look looks (kind-at el r c new?)))
  (define in? (and range (grid-range-contains? range r c)))
  (define st (style-at el r c new?))
  (paint-cell-ground el g looks in? kl st x y cw rh)
  (define d (drawing-at el r c new?))
  (define drawn? (and d (as-cell g el r c (lambda () (paint-drawing el g d (hash-set (hash-ref looks 'look) 'foreground (cell-ink el looks in? kl st)) x y cw rh)))))
  (define mark (and st (cell-style-mark st)))
  (when mark (mark! mark x y cw))
  (unless (or (and drawn? (not (cell-drawing-text? d)))
              (and e (= r (draft-row e)) (= c (draft-column e)))
              (and (pair? runs) (for/or ([one (in-list runs)]) (= c (run-column one)))))
    (as-cell g el r c (lambda () (paint-cell-text el g looks r c x y cw rh (align-at el r c new?) in? kl st new?)))
    ;; the line for a new row says what it is, until it is typed in
    (when (and new? (zero? c) (not in?))
      (paint-text g (word 'new-row) x y cw rh (font-of looks) (heading-ink looks) 'start)))
  (define line (line-of-cells looks))
  (define (line! x y w h) (draw-look! g x y w h lines (lambda (g x y w h look) (when line (fill-rect! g line x y w h)))))
  (define right (+ x cw -1))
  ;; no line through a text that goes on over it
  (unless (and (pair? runs) (for/or ([one (in-list runs)]) (< (+ (run-x one) pad -1) right (+ (run-x one) (run-w one) (- pad)))))
    (line! right y 1 rh))
  (line! x (+ y rh -1) cw 1)
  (and st (cell-style-border st)))
;; What is under a cell's text: its fill, or the look of its kind or of the selection.
(define (paint-cell-ground el g looks in? kl st x y cw rh)
  (define selected (hash-ref looks 'selected))
  (define fill (and st (cell-style-fill st)))
  (cond
    ;; a selected cell keeps its fill, under a tint of the selection
    [fill
     (fill-rect! g (cell-color el fill) x y cw rh)
     (define tint (and in? (look-ref selected 'background)))
     (cond [(or (string? tint) (rgba? tint)) (draw-look! g x y cw rh (hash-set selected 'background (color-with-alpha tint 0.5)) (fill-ground #f))]
           [tint (draw-look! g x y cw rh selected (fill-ground #f))])]          ; a gradient or a material
    [(or in? kl) (draw-look! g x y cw rh (if in? selected kl) (fill-ground #f))]))
;; The same over the view's own, with no grid line in it: for the gap in a double line.
(define (paint-ground el g looks range r c x y cw rh)
  (define bg (look-ref (hash-ref looks 'look) 'background))
  (when bg (fill-rect! g bg x y cw rh))
  (paint-cell-ground el g looks (and range (grid-range-contains? range r c)) (kind-look looks (kind-at el r c)) (style-at el r c) x y cw rh))
;; What the program draws in a cell, in its box and no further, as one piece: one that fails leaves nothing. -> whether it was drawn
(define (paint-drawing el g d look x y w h)
  (define own (recording-gfx g))
  (define done? (perform #:default #f #:element el #:kind 'paint #:name 'cell-drawing
                         (lambda () ((cell-drawing-draw d) own w h look) #t)))
  (when done? (call-with-clip g x y w h (lambda () (draw-list! g (recorded own) x y))))
  done?)
;; The ink of a cell's text.
(define (cell-ink el looks in? kl st)
  (define ink (ink-of looks))
  (define fill (and st (cell-style-fill st)))
  (define own (and st (or fill (not in?)) (text-style-color (cell-style-text st))))
  (cond [own (cell-color el own)] [(and in? (not fill)) (look-ref (hash-ref looks 'selected) 'foreground ink)] [kl (look-ref kl 'foreground ink)] [else ink]))
;; The text of (r, c) in a box, which is its cell's or that of a run. in?: whether the cell is selected; kl: its kind's look, or #f; st: its style, or #f
(define (paint-cell-text el g looks r c x y w h align in? kl st new?)
  (define ink (cell-ink el looks in? kl st))
  (define t (grid-view-text-at el r c new?))
  (if st
      (draw-styled! el g t x y w h (cell-font el r c st) ink align st)
      (paint-text g t x y w h (look-ref (or kl (hash-ref looks 'look)) 'font (font-of looks)) ink align)))
(define (paint-run el g looks range one r y h)
  (define c (run-column one))
  (as-cell g el r c
    (lambda () (paint-cell-text el g looks r c (run-x one) y (run-w one) h (run-align one) (and range (grid-range-contains? range r c)) (kind-look looks (kind-at el r c)) (style-at el r c) #f))))
;; On a page (rally #766): a cell of a table, in its row. What is drawn last, the headings, is read first, and a cell with nothing in it is there too,
;; since a reader counts the cells of a row. So all of them are told of before one is drawn.
(define (mark-table! el g pl rows)
  (define columns (sort (map car (append (plan-frozen-columns pl) (plan-columns pl))) <))
  (define headed? (headings? el))
  (when headed?
    (as-row g 'headings (lambda () (draw-marked! g 'corner 'TD void)))
    (for ([c (in-list columns)]) (as-heading g 'headings (list 'heading c) 'column void)))
  (for ([r (in-list (sort rows <))])
    (when headed? (as-heading g r 'number 'row void))
    (for ([c (in-list columns)])
      (define m (merged el r c))
      ;; one that is merged is told of where the first of its cells in view is
      (when (or (not m) (and (= r (max (grid-range-top m) (apply min rows))) (= c (max (grid-range-left m) (car columns))))) (as-cell g el r c void)))))
(define (as-row g r draw) (draw-marked! g (list 'row r) 'TR draw))
(define (as-cell g el r c draw)
  (cond
    [(gfx-marking g)
     (define kind (kind-at el r c (new-row? el r)))
     (define head (case kind [(header) 'column] [(row-header) 'row] [else #f]))
     (define m (merged el r c))
     (as-row g r (lambda ()
                   (draw-marked! g (list 'cell c) (if head 'TH 'TD) draw #:scope head
                                 #:rows (if m (add1 (- (grid-range-bottom m) (grid-range-top m))) 1) #:columns (if m (add1 (- (grid-range-right m) (grid-range-left m))) 1))))]
    [else (draw)]))
(define (as-heading g r key scope draw) (as-row g r (lambda () (draw-marked! g key 'TH draw #:scope scope))))
(define (kind-look looks kind) (case kind [(header row-header section) (hash-ref looks kind)] [else #f]))

;; The active cell's ring.
(define (paint-active-cell el g pl looks sel)
  (define look (hash-ref looks 'look)) (define active (hash-ref looks 'active))
  (define r (grid-selection-row sel)) (define c (grid-selection-column sel))
  (define m (merged el r c))
  ;; a cell that goes over the edge of the frozen rows or columns has a part in each
  (define (parts at end edge) (if (and end (< at edge) (>= end edge)) (list at edge) (list at)))
  (define ring (if (active? el) (look-ref look 'focus) (look-ref active 'border (look-ref look 'focus))))
  (define (draw-active! g x y w h look) (stroke-rect! g ring 2 (+ x 1) (+ y 1) (- w 2) (- h 2)))
  (for* ([r (in-list (parts r (and m (grid-range-bottom m)) (frozen el)))] [c (in-list (parts c (and m (grid-range-right m)) (frozen-columns el)))])
    (define cr (cell-rect el r c))
    (when cr
      (call-in-cells el g pl r c
        (lambda () (draw-look! g (rect-x cr) (rect-y cr) (rect-w cr) (rect-h cr) active draw-active!))))))

;; The headings: letters across the top, numbers down the side, the corner.
(define sort-mark-size 12)
(define (paint-headings el g pl looks range)
  (define heading (hash-ref looks 'heading)) (define heading-sel (hash-ref looks 'heading-selected))
  (define font (font-of looks))
  (define-values (w h gw hh top) (values (plan-w pl) (plan-h pl) (plan-gutter pl) (plan-heading pl) (plan-top pl)))
  (define ink (heading-ink looks))
  (define line (look-ref heading 'border (line-of-cells looks)))
  (define (ink-if on?) (if on? (look-ref heading-sel 'foreground ink) ink))
  (draw-look! g 0 0 w hh heading (fill-ground #f))
  (draw-look! g 0 0 gw h heading (fill-ground #f))
  (define (paint-letters columns)
    (for ([p (in-list columns)])
      (define c (car p)) (define x (cdr p)) (define cw (col-w el c))
      (define on? (and range (<= (grid-range-left range) c (grid-range-right range))))
      (when on? (draw-look! g x 0 cw hh heading-sel (fill-ground #f)))
      (define mark (sorted-mark el c))
      (define mark-w (if mark (+ sort-mark-size 6) 0))
      (as-heading g 'headings (list 'heading c) 'column (lambda () (paint-text g (grid-source-column-label (src el) c) x 0 (max 0 (- cw mark-w)) hh font (ink-if on?) 'center)))
      (when mark (draw-icon! g mark (+ x (- cw sort-mark-size 6)) (floor (/ (- hh sort-mark-size) 2)) sort-mark-size (ink-if on?)))
      (when (and (focused? el) (eqv? c (heading-on el))) (draw-ring! g el (+ x 2) 2 (- cw 5) (- hh 5) (hash-ref looks 'look)))
      (when line (fill-rect! g line (+ x cw -1) 0 1 hh))))
  (define (paint-number placed)
    (define r (placed-row-index placed)) (define y (placed-row-y placed)) (define rh (placed-row-height placed))
    (define on? (and range (<= (grid-range-top range) r (grid-range-bottom range))))
    (when on? (draw-look! g 0 y gw rh heading-sel (fill-ground #f)))
    (as-heading g r 'number 'row (lambda () (paint-text g (grid-view-row-label el r) 0 y gw rh font (ink-if on?) 'end)))
    (when line (fill-rect! g line 0 (+ y rh -1) gw 1)))
  (define-values (frozen-rows body-rows) (frozen-and-body el))
  (define left (plan-left pl))
  (call-with-clip g left 0 (max 0 (- w left)) hh (lambda () (paint-letters (plan-columns pl))))
  (call-with-clip g gw 0 (max 0 (- (min left w) gw)) hh (lambda () (paint-letters (plan-frozen-columns pl))))
  (call-with-clip g 0 top gw (max 0 (- h top)) (lambda () (for-each paint-number body-rows)))
  (for-each paint-number frozen-rows)
  (when line
    (fill-rect! g line 0 (- hh 1) w 1)
    (fill-rect! g line (- gw 1) 0 1 h)))
;; The bars, over the grid: a strip each in the headings' look, and the thumb; and the border around it all.
(define (paint-bars el g w h)
  (define look (element-look el))
  (define line (look-ref (element-look el 'gridline) 'border (look-ref look 'border)))
  (define strip (or (look-ref (element-look el 'heading) 'background) (look-ref look 'background)))
  (define thumb (look-ref look 'foreground))
  (define vh (view-h el))
  ;; the strip down the side, and its edge towards the cells
  (define left (view-x el))
  (define side (if (> left 0) 0 (view-w el)))
  (when (bar-down? el)
    (when strip (fill-rect! g strip side 0 bar-size h))
    (when line (fill-rect! g line (if (> left 0) (sub1 left) side) 0 1 h))
    (define place ((scroll-bar-place (down-bar el))))
    (when place
      (draw-scroll-thumb! g el (+ side 3) (+ (body-top el) (car place) scroll-thumb-inset) 4 (max 0 (- (cdr place) (* 2 scroll-thumb-inset))) thumb)))
  (when (bar-across? el)
    (when strip (fill-rect! g strip 0 vh w bar-size))
    (when line (fill-rect! g line 0 vh w 1))
    (define place ((scroll-bar-place (across-bar el))))
    (when place
      (draw-scroll-thumb! g el (+ left (body-left el) (car place) scroll-thumb-inset) (+ vh 3) (max 0 (- (cdr place) (* 2 scroll-thumb-inset))) 4 thumb)))
  (when (look-ref look 'border)
    (stroke-rect! g (look-ref look 'border) 1 0.5 0.5 (- w 1) (- h 1))))
