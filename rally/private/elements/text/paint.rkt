#lang racket/base
;; Draws a text view: its rows as they are placed, the selection and the carets in them, the gutter, and what a program draws over it.
(require racket/list "../../base/geom.rkt" "../../base/text-lib.rkt" "../../base/rich-text.rkt" "../../drawing/gfx.rkt" "../../drawing/look.rkt" "../../drawing/color.rkt"
         "../../drawing/text-style.rkt" "../../tree/element.rkt" "../../tree/text-decoration.rkt" "../../mechanisms/text-flow.rkt" "../../mechanisms/placed-text.rkt"
         "../../mechanisms/text-view-state.rkt" "../../paint-kit/base.rkt" "../../paint-kit/text-flow.rkt" "state.rkt" "document.rkt" "geometry.rkt" "sheets.rkt" "edges.rkt" "bar.rkt" "column.rkt")
(require (only-in "../../mechanisms/page-layout.rkt" sheet-width sheet-height page-setup-sheet? paged-page-setup))
(provide paint paint-placement! paint-overlay)

(define (paint el g w h)
  (define look (element-look el))
  (define-values (_f drawn) (shown el))
  (define p (placed-in-sight el))
  (define edge (if (boxed? el) 1 0))
  (hash-remove! (element-data el) 'caret-rect)
  (when (boxed? el)
    (draw-box! g 0 0 w h look)
    (when (typing? el) (draw-ring! g el 0 0 w h look)))
  (call-with-clip g edge edge (max 0 (- w edge edge)) (max 0 (- h edge edge))
    (lambda ()
      (when (and (look-ref look 'background) (not (boxed? el)) (not (paper el))) (fill-rect! g (look-ref look 'background) 0 0 w h))
      (define-values (tx tw) (text-column el))
      (define s (or drawn (view el)))
      (cond [(paper el)
             (define z (sheet-zoom el))
             (define (sheets) (paint-sheets el g p s (/ w z) (/ h z)))
             (if (= z 1) (sheets) (call-with-transform g 0 0 #:scale z sheets))]
            [else (paint-placement! el g p s tx tw 0 w)])
      (paint-bar el g p w)
      (paint-overview el g w h))))

;; The sheets of paper in view, on their desk, and what is on them. A surface that is a sheet itself, as a printer's is, has its own ground.
(define (paint-sheets el g p s w h)
  (define f (placement-flow p))
  (define pages (pages-of el f))
  (define sheets (sheets-in-view el))
  (define (setup-of sheet) (paged-page-setup pages (car sheet)))
  (unless (page-setup-sheet? (paper el))
    (draw-part! g el 'desk 0 0 w h)
    (for ([sheet (in-list sheets)]) (define on (setup-of sheet)) (draw-part! g el 'page (sheet-left el on) (cdr sheet) (sheet-width on) (sheet-height on))))
  (define again (rows-again-on-sheets el))
  (define edges (edges-in-view el))
  ;; those on sheets that are as wide and stand below one another together, and so all in one, in most texts
  (define kinds (group-by (lambda (sheet) (define on (setup-of sheet)) (define-values (tx tw) (sheet-column el on)) (list (sheet-left el on) (sheet-width on) tx tw)) sheets))
  (for ([kind (in-list kinds)])
    (define on (setup-of (car kind)))
    (define left (sheet-left el on))
    (define-values (tx tw) (sheet-column el on))
    (define (on-these rows)
      (if (null? (cdr kinds)) rows
          (filter (lambda (r) (for/or ([sheet (in-list kind)]) (<= (cdr sheet) (placed-row-top r) (placed-row-bottom r) (+ (cdr sheet) (sheet-height (setup-of sheet)))))) rows)))
    (call-with-clip g (max 0 left) 0 (max 0 (- (min w (+ left (sheet-width on))) (max 0 left))) h
      (lambda ()
        (paint-placement! el g (placement f (on-these again)) #f tx tw tx tw)
        (paint-placement! el g (placement f (on-these (placement-rows p))) s tx tw tx tw)
        (for ([e (in-list edges)] #:when (or (null? (cdr kinds)) (assv (sub1 (edge-page e)) kind))) (paint-placement! el g (edge-placement e) #f tx tw tx tw))))))

;; Draws the rows of a placement (placed-text.rkt), in the view el's look, with the selection and the carets of state s, or none for #f. tx, tw: the text's
;; column, which cuts the letters; gx, gw: where the ground of a line is that has one.
(define (paint-placement! el g placement s tx tw gx gw)
  (define look (element-look el))
  (define f (placement-flow placement))
  (define focused? (typing? el))
  (define thin (max 1 (unzoomed el 1)))   ; a caret is no less than this on sheets that are drawn smaller
  (define zoom (sheet-zoom el))
  (define sel-look (element-look el 'selection))
  (define sel (look-ref sel-look 'background))
  ;; of a selection of many ranges, those that show: a state for each, with the place its caret is in
  (define lines (map placed-line-line (placement-text-lines placement)))
  (define top (if (pair? lines) (flow-row-start (first lines)) 0))
  (define bottom (if (pair? lines) (flow-row-end (last lines)) 0))
  (define ranges
    (for/list ([q (in-list (if s (view-singles s) '()))] #:when (and (<= (view-selection-from q) bottom) (>= (view-selection-to q) top)))
      (cons q (flow-place-at f (text-view-state-caret q) (text-view-state-affinity q)))))
  ;; where the selection is whole cells of a table, where each of them starts: they are filled, and have no caret
  (define whole-cells (and s (text-view-state-corners s) (for/hasheqv ([r (in-list (ranges-of s))]) (values (sel-range-from r) #t))))
  (define drop-at (let ([at (text-state-drop-at (state el))]) (and s at (<= (car at) (rope-length (text-flow-text f))) at)))
  (define drop-place (and drop-at (flow-place-at f (car drop-at) (cdr drop-at))))
  (define (at-place? place r p) (and place (eq? (flow-place-line place) r) (eq? (flow-place-row place) (flow-place-row p))))
  ;; What draw does, cut at the text's column and where the row is.
  (define (in-column at draw)
    (call-with-clip g (- tx 2) (placed-row-top at) (+ tw 4 (pad-x el)) (- (placed-row-bottom at) (placed-row-top at)) draw))
  ;; row-y: the line's top, with the space above it. y and rh: its line's top and height
  (define (paint-line l)
    (define p (placed-line-place l))
    (define r (placed-line-line l))
    (define cell (flow-place-cell p))
    (define-values (x row-y y rh) (values (placed-line-x l) (placed-line-y l) (placed-line-top l) (placed-line-height l)))
    (define spans (for*/list ([q+place (in-list ranges)] [q (in-value (car q+place))]
                              #:when (and (not (and cell whole-cells)) (< (view-selection-from q) (view-selection-to q))
                                          (<= (view-selection-from q) (flow-row-end r)) (> (view-selection-to q) (flow-row-start r))))
                    (cons (view-selection-from q) (view-selection-to q))))
    (define line-ground (text-style-background (row-look-style (flow-row-look r))))
    (when line-ground
      (define-values (from width) (if cell (cell-room (flow-place-row p) cell (placed-row-x (placed-line-row l))) (values gx gw)))
      (fill-rect! g (flow-color f line-ground) from y width rh))
    ;; beside a table's row the gutter has the marks of its first column
    (when (and (pair? (gutter-columns el)) (not (and cell (> (text-table-cell-column cell) 0)))) (paint-gutter el g f r row-y))
    (in-column (placed-line-row l)
      (lambda ()
        (draw-flow-row! g f r x row-y
          #:under (lambda ()
                    (for ([span (in-list spans)])
                      (define from (car span)) (define to (cdr span))
                      (for ([sp (in-list (flow-spans f r from to))]) (draw-look! g (+ x (car sp)) y (cdr sp) rh sel-look (fill-ground #f)))
                      ;; a line break that is selected shows as a little more than the line
                      (when (and (flow-row-last? r) (<= from (flow-row-end r)) (> to (flow-row-end r)))
                        (draw-look! g (+ x (if (flow-row-rtl? r) (- (flow-row-left r) 6) (flow-row-width r))) y 6 rh sel-look (fill-ground #f))))))
        ;; an image covers what is under it, so a selected one is tinted
        (when (and sel (pair? spans))
          (define covered (append* (for/list ([span (in-list spans)]) (flow-spans f r (car span) (cdr span)))))
          (define tint (color-with-alpha sel 0.5))
          (for ([b (in-list (flow-row-shown r))] #:when (inline-image? (flow-shown-content b)))
            (define at (flow-shown-bounds b))
            (when (for/or ([sp (in-list covered)]) (<= (car sp) (+ (rect-x at) 0.5) (+ (car sp) (cdr sp))))
              (fill-rect! g tint (+ x (rect-x at)) (+ row-y (rect-y at)) (rect-w at) (rect-h at)))))
        (when (at-place? drop-place r p)
          (fill-rect! g (look-ref look 'foreground) (floor (+ x (flow-caret-x f r (car drop-at) (cdr drop-at)))) (+ y 1) thin (- rh 2)))
        (for ([q+place (in-list ranges)] #:when (at-place? (cdr q+place) r p))
          (define q (car q+place)) (define caret (text-view-state-caret q))
          (define cx (floor (+ x (flow-caret-x f r caret (text-view-state-affinity q)))))
          ;; the main one is where the input method's window goes
          (when (= caret (text-view-state-caret s)) (hash-set! (element-data el) 'caret-rect (zoomed-rect el (rect cx y 1 rh))))
          (when (and focused? (not whole-cells) (= caret (text-view-state-anchor q))) (fill-rect! g (look-ref look 'foreground) cx (+ y 1) thin (- rh 2)))))))
  (define (paint-table-row at)
    (in-column at
      (lambda ()
        (draw-flow-cells! g f (placed-row-row at) (placed-row-x at) (placed-row-y at) #:line (look-ref (element-look el 'table-line) 'border #f)
          #:guide (and s (table-guide el)) #:zoom zoom
          #:closed (if (cut-row? at)
                       (cons (and (cut-row-after? at) (max 0 (- (placed-row-top at) (placed-row-y at))))
                             (and (cut-row-before? at) (- (min (placed-row-bottom at) (+ (placed-row-y at) (flow-row-height (placed-row-row at)))) (placed-row-y at))))
                       '(#f . #f))
          #:over (lambda (cell b)
                   (when (and whole-cells (hash-ref whole-cells (text-table-cell-from cell) #f))
                     (draw-look! g (rect-x b) (rect-y b) (rect-w b) (rect-h b) sel-look (fill-ground #f)))))
        (for ([l (in-list (placed-row-lines f at))]) (draw-flow-box! g f (placed-line-line l) (placed-line-x l) (placed-line-y l) #:zoom zoom))))
    (paint-lines at))
  (define (paint-lines at) (for ([l (in-list (placed-row-lines f at))] #:when (placed-line-in-sight? l)) (paint-line l)))
  ;; what is behind the paragraphs, under all of their letters, which may reach out of their row
  (for ([at (in-list (placement-rows placement))] #:when (flow-line? (placed-row-row at)))
    (define-values (from to) (values (max (placed-row-y at) (placed-row-top at)) (min (+ (placed-row-y at) (flow-row-height (placed-row-row at))) (placed-row-bottom at))))
    (when (flow-row-boxed? (placed-row-row at))
      (call-with-clip g (- tx 2) from (+ tw 4) (max 0 (- to from)) (lambda () (draw-flow-box! g f (placed-row-row at) (placed-row-x at) (placed-row-y at) #:zoom zoom)))))
  ;; each row in a clip of its own, so that a key repaints the rows it changed (#:damage-differences?)
  (for ([at (in-list (placement-rows placement))])
    (define r (placed-row-row at)) (define row-y (placed-row-y at))
    (cond
      [(flow-line? r)
       ;; with room for letters that reach out of their row, as stacked accents do
       (define rh (flow-row-line-height r))
       (define spill (ceiling (/ rh 2)))
       (call-with-clip g (min gx (- tx 2)) (floor (- (+ row-y (flow-row-space-before r)) spill)) (max gw (+ tw 4 (pad-x el))) (ceiling (+ rh spill spill 1)) (lambda () (paint-lines at)))]
      [else
       ;; a table's row is cut at its edges, where a merged cell goes on in the next, and where less of it shows
       (define from (max row-y (placed-row-top at)))
       (call-with-clip g (min gx (- tx 2)) from (max gw (+ tw 4 (pad-x el))) (max 0 (- (min (+ row-y (flow-row-height r)) (placed-row-bottom at)) from)) (lambda () (paint-table-row at)))])))
;; The color of what shows a person who edits where the cells are of a table without lines. It is not printed, nor drawn where nobody edits: in
;; headers and footers, and in the rows that stand again on a page.
(define (table-guide el)
  (define line (look-ref (element-look el 'table-guide) 'border #f))
  (and line (not (property el 'read-only?)) (not (and (paper el) (page-setup-sheet? (paper el)))) line))
;; Where a cell's part of a row starts, and how wide it is, with the row's left end at x.
(define (cell-room row cell x)
  (define b (for/first ([c (in-list (flow-row-cells row))] #:when (eq? (flow-cell-cell c) cell)) (flow-cell-bounds c)))
  (values (+ x (rect-x b)) (rect-w b)))
(define (paint-gutter el g f r y)
  (when (flow-row-first? r)
    (define marks (row-look-gutter (flow-row-look r)))
    (for/fold ([left (gutter-left el)]) ([c (in-list (gutter-columns el))])
      (define right (+ left (ceiling (* (cdr c) (digit el)))))
      (for ([m (in-list marks)] #:when (eq? (gutter-mark-column m) (car c)))
        (draw-flow-text! g f (gutter-mark-text m) (or (gutter-mark-style m) 'line-number) right (+ y (flow-row-baseline r)) #:right? #t))
      (+ right column-gap))))
;; What the application draws over the text, above the elements in it and inside the text's column.
(define (paint-overlay el g w h)
  (define over (property el 'overlay))
  (when over
    (define-values (tx tw) (text-column el))
    (define edge (if (boxed? el) 1 0))
    (define z (sheet-zoom el))
    (call-with-clip g (* z (- tx 2)) edge (* z (+ tw 4)) (max 0 (- h edge edge))
      (lambda ()
        (over g (case-lambda [(pos) (text-view-position-rect el pos)]
                             [(from to) (text-view-range-rects el from to)]))))))

;; Every line of the text, as a bar of its length, beside the scroll bar. A press there is handled by pointer.rkt.
(define (paint-overview el g w h)
  (when (overview-shown? el)
    (define t (editor-state-text (text-view-document el)))
    (define n (max 1 (rope-line-count t)))
    (define left (overview-left el))
    (define ink (look-ref (element-look el) 'foreground))
    (define faint (and ink (color-with-alpha ink 0.35)))
    (define mark (look-ref (element-look el) 'accent ink))
    (when faint
      (fill-rect! g faint left 0 overview-width h)
      (define row (max 1 (/ h n)))
      (for ([line (in-range 1 (add1 n))])
        (define from (rope-line->offset t line))
        (define len (max 0 (- (rope-line-end t line) from)))
        (define wide (* overview-width (min 1 (/ len 80))))
        (when (positive? wide)
          (fill-rect! g ink (+ left 2) (* (sub1 line) row) (max 1 (- wide 4)) (max 1 (- row 0.5))))))
    (when mark
      (define top (sub1 (rope-offset->line t (text-view-state-top (view el)))))
      (define shown (max 1 (inexact->exact (ceiling (* n (/ (view-height el) (max 1 h)))))))
      (fill-rect! g (color-with-alpha mark 0.2) left (* top (/ h n)) overview-width (min h (* shown (/ h n)))))))
