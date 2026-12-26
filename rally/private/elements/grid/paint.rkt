#lang racket/base
;; How a grid looks.
(require racket/lazy-require racket/list "../../base/geom.rkt" "../../drawing/gfx.rkt" "../../tree/element.rkt" "../../mechanisms/grid-source.rkt"
         "../../base/row-scroll.rkt" "../../paint-kit/scroll-bar.rkt" (only-in "../../base/words.rkt" word)
         (only-in "../../drawing/color.rkt" color-with-alpha rgba?) "../../drawing/text-style.rkt"
         (only-in "../../drawing/theme.rkt" theme-metrics) "../../runtime/element-services.rkt"
         (only-in "../../drawing/look.rkt" text-size fit-text draw-label!) "../../paint-kit/base.rkt" "state.rkt" "table.rkt" "merges.rkt"
         "styled.rkt" "heights.rkt" "geometry.rkt" "scroll.rkt" "selection.rkt" "editing.rkt" "editor.rkt" "drag.rkt")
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
    (when cr (call-in-cells el g pl (draft-row e) (draft-column e) (lambda () (paint-editor! el g cr e (hash-ref looks 'editor))))))
  (when (headings? el) (paint-headings el g pl looks range))
  (paint-cells-drop el g w h)
  (when (and (zero? (nrows el)) (property el 'empty))
    (define gw (plan-gutter pl))
    (paint-text g (property el 'empty) gw (plan-heading pl) (- w gw) (row-h el) (font-of looks) (heading-ink looks) 'start)))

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
  (define merges (merges-shown el))
  (define any? (positive? (hash-count merges)))
  (define styled? (styles? el))                ; without styles no text can go on over other cells
  (define with-borders '())                    ; the cells that have one, which are drawn over all the cells
  (for* ([rs (in-list (list body-rows frozen-rows))] #:when (pair? rs) [cs (in-list (list (plan-columns pl) (plan-frozen-columns pl)))] #:when (pair? cs))
    (define-values (first-row first-column) (values (placed-row-index (car rs)) (caar cs)))
    (define drawn (make-hasheq))               ; the merged cells, each of which is drawn where the first of its cells is
    (call-in-cells el g pl first-row first-column
      (lambda ()
        (for ([placed (in-list rs)])
          (define r (placed-row-index placed))
          (define runs (if styled? (row-runs el r cs (and e (= r (draft-row e)) (draft-column e))) '()))
          (for ([p (in-list cs)])
            (define c (car p))
            (define m (and any? (merge-of (hash-ref merges r '()) r c)))
            (cond
              [(not m)
               (define-values (x y w h) (values (cdr p) (placed-row-y placed) (col-w el c) (placed-row-height placed)))
               (define border (paint-cell el g looks range e runs r c x y w h))
               (when border
                 (set! with-borders (cons (bordered border (cons first-row first-column) x y w h (list (cons x w)) (list (cons y h)) (zero? r) (zero? c))
                                          with-borders)))]
              [(hash-ref drawn m #f) (void)]
              [else
               (hash-set! drawn m #t)
               (define-values (r c) (values (grid-range-top m) (grid-range-left m)))
               (define b (merge-rect el m first-row first-column))
               (define border (paint-cell el g looks range e '() r c (rect-x b) (rect-y b) (rect-w b) (rect-h b)))
               (when border
                 (set! with-borders
                       (cons (bordered border (cons first-row first-column) (rect-x b) (rect-y b) (rect-w b) (rect-h b)
                                       (for/list ([p (in-list cs)] #:when (<= c (car p) (grid-range-right m))) (cons (cdr p) (col-w el (car p))))
                                       (for/list ([p (in-list rs)] #:when (<= r (placed-row-index p) (grid-range-bottom m))) (cons (placed-row-y p) (placed-row-height p)))
                                       (zero? r) (zero? c))
                             with-borders)))]))
          (for ([one (in-list runs)])
            (paint-run el g looks range one r (placed-row-y placed) (placed-row-height placed)))))))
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
                    (lambda (line) (cell-color el (or (cell-line-color line) 'stroke))))))
;; (r, c) in its box, which for a merged one is all of it. runs: the texts of its row that go over their cell's edge, which are drawn
;; after the cells. -> the cell's border, or #f
(define (paint-cell el g looks range e runs r c x y cw rh)
  (define selected (hash-ref looks 'selected)) (define lines (hash-ref looks 'gridline))
  (define kl (kind-look looks (kind-at el r c)))
  (define in? (and range (grid-range-contains? range r c)))
  (define st (style-at el r c))
  (define fill (and st (cell-style-fill st)))
  (cond
    ;; a selected cell keeps its fill, under a tint of the selection
    [fill
     (fill-rect! g (cell-color el fill) x y cw rh)
     (define tint (and in? (look-ref selected 'background)))
     (cond [(or (string? tint) (rgba? tint)) (draw-look! g x y cw rh (hash-set selected 'background (color-with-alpha tint 0.5)) (fill-ground #f))]
           [tint (draw-look! g x y cw rh selected (fill-ground #f))])]          ; a gradient or a material
    [(or in? kl) (draw-look! g x y cw rh (if in? selected kl) (fill-ground #f))])
  (unless (or (and e (= r (draft-row e)) (= c (draft-column e)))
              (and (pair? runs) (for/or ([one (in-list runs)]) (= c (run-column one)))))
    (paint-cell-text el g looks r c x y cw rh (align-at el r c) in? kl st)
    ;; the line for a new row says what it is, until it is typed in
    (when (and (zero? c) (new-row? el r) (not in?))
      (paint-text g (word 'new-row) x y cw rh (font-of looks) (heading-ink looks) 'start)))
  (define line (line-of-cells looks))
  (define (line! x y w h) (draw-look! g x y w h lines (lambda (g x y w h look) (when line (fill-rect! g line x y w h)))))
  (define right (+ x cw -1))
  ;; no line through a text that goes on over it
  (unless (and (pair? runs) (for/or ([one (in-list runs)]) (< (+ (run-x one) pad -1) right (+ (run-x one) (run-w one) (- pad)))))
    (line! right y 1 rh))
  (line! x (+ y rh -1) cw 1)
  (and st (cell-style-border st)))
;; The text of (r, c) in a box, which is its cell's or that of a run. in?: whether the cell is selected; kl: its kind's look, or #f; st: its style, or #f
(define (paint-cell-text el g looks r c x y w h align in? kl st)
  (define look (hash-ref looks 'look)) (define ink (ink-of looks))
  (define fill (and st (cell-style-fill st)))
  (define plain-ink
    (cond [(and in? (not fill)) (look-ref (hash-ref looks 'selected) 'foreground ink)] [kl (look-ref kl 'foreground ink)] [else ink]))
  (cond
    [st
     (define own (and (or fill (not in?)) (text-style-color (cell-style-text st))))
     (draw-styled! el g (grid-view-text-at el r c) x y w h (cell-font el r c st) (if own (cell-color el own) plain-ink) align st)]
    [else (paint-text g (grid-view-text-at el r c) x y w h (look-ref (or kl look) 'font (font-of looks)) plain-ink align)]))
(define (paint-run el g looks range one r y h)
  (define c (run-column one))
  (paint-cell-text el g looks r c (run-x one) y (run-w one) h (run-align one) (and range (grid-range-contains? range r c)) (kind-look looks (kind-at el r c)) (style-at el r c)))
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
      (paint-text g (grid-source-column-label (src el) c) x 0 cw hh font (ink-if on?) 'center)
      (when line (fill-rect! g line (+ x cw -1) 0 1 hh))))
  (define (paint-number placed)
    (define r (placed-row-index placed)) (define y (placed-row-y placed)) (define rh (placed-row-height placed))
    (define on? (and range (<= (grid-range-top range) r (grid-range-bottom range))))
    (when on? (draw-look! g 0 y gw rh heading-sel (fill-ground #f)))
    (paint-text g (grid-view-row-label el r) 0 y gw rh font (ink-if on?) 'end)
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
  (define thumb (or (look-ref look 'border) (look-ref look 'foreground)))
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
