#lang racket/base
;; Draws a text view: its rows as they are placed, the selection and the carets in them, the gutter, and what a program draws over it.
(require racket/list "../../base/geom.rkt" "../../base/text-lib.rkt" "../../base/rich-text.rkt" "../../drawing/gfx.rkt" "../../drawing/look.rkt" "../../drawing/color.rkt"
         "../../drawing/text-style.rkt" "../../tree/element.rkt" (only-in "../../tree/action.rkt" perform) "../../tree/text-decoration.rkt" "../../tree/floating.rkt" "../../mechanisms/text-flow.rkt" "../../mechanisms/placed-text.rkt"
         "../../mechanisms/text-view-state.rkt" "../../paint-kit/base.rkt" "../../paint-kit/text-flow.rkt" "state.rkt" "document.rkt" "geometry.rkt" "sheets.rkt" "edges.rkt" "floats.rkt" "bar.rkt" "column.rkt" "margin.rkt" "parts.rkt" (submod "../../paint-kit/text-flow.rkt" in-parts)
         (submod "../../drawing/gfx.rkt" recording))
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
            [else (beside el g s w h (lambda () (paint-placement! el g p s tx tw 0 w)))])
      (paint-bar el g p w))))

;; What stands under the text, what text draws, and what stands over the text or beside it. s: the state whose selection tints what is selected
(define (beside el g s w h text)
  (define all (floats-shown el))
  (define edges (edge-floats-shown el))
  (define tint (let ([sel (look-ref (element-look el 'selection) 'background)]) (and sel (color-with-alpha sel 0.5))))
  (define ((painted s) one)
    (define c (floating-content (float-what (shown-float-float one))))
    (when (inline-image? c)
      (define b (shown-float-bounds one))
      (define (draw)
        (draw-image! g (inline-image-picture c) (rect-x b) (rect-y b) #:size (cons (rect-w b) (rect-h b)))
        (define at (float-at (shown-float-float one)))
        (when (and tint s (for/or ([span (in-list (selected-spans s))]) (and (<= (car span) at) (< at (cdr span))))) (fill-rect! g tint (rect-x b) (rect-y b) (rect-w b) (rect-h b))))
      (define on (or (shown-float-sheet one) (rect 0 0 w h)))
      (define (shown!) (call-with-clip g (rect-x on) (rect-y on) (rect-w on) (rect-h on) draw))
      (define about (inline-image-description c))
      (if (equal? about "") (shown!) (draw-marked! g (list 'float (float-at (shown-float-float one))) 'Figure shown! #:alt about #:leaf? #t))))
  (define-values (under over) (partition float-under? all))
  (define-values (edges-under edges-over) (partition float-under? edges))
  (for-each (painted #f) edges-under)
  (for-each (painted s) under)
  (text)
  (for-each (painted #f) edges-over)
  (for-each (painted s) over))

;; The sheets of paper in view, on their desk, and what is on them. A surface that is a sheet itself, as a printer's is, has its own ground.
(define (paint-sheets el g p s w h)
  (define f (placement-flow p))
  (define pages (pages-of el f))
  (define sheets (sheets-in-view el))
  (define (setup-of sheet) (paged-page-setup pages (car sheet)))
  (unless (page-setup-sheet? (paper el))
    (draw-part! g el 'desk 0 0 w h)
    (for ([sheet (in-list sheets)]) (define on (setup-of sheet)) (draw-part! g el 'page (sheet-left el (car sheet)) (cdr sheet) (sheet-width on) (sheet-height on))))
  (define again (rows-again-on-sheets el))
  (define edges (filter (lambda (e) (not (margin-edited? el e))) (edges-in-view el)))
  ;; those on sheets that are as wide and stand right below one another together, and so all in one, in most texts
  (define kinds (group-by (lambda (sheet) (define on (setup-of sheet)) (define-values (tx tw) (sheet-column el (car sheet))) (list (sheet-left el (car sheet)) (sheet-width on) tx tw)) sheets))
  (define (paint-kind kind)
    (define on (setup-of (car kind)))
    (define left (sheet-left el (caar kind)))
    (define-values (tx tw) (sheet-column el (caar kind)))
    (define (on-these rows)
      (if (null? (cdr kinds)) rows
          (filter (lambda (r) (and (= (placed-row-x r) tx) (for/or ([sheet (in-list kind)]) (<= (cdr sheet) (placed-row-top r) (placed-row-bottom r) (+ (cdr sheet) (sheet-height (setup-of sheet))))))) rows)))
    (call-with-clip g (max 0 left) 0 (max 0 (- (min w (+ left (sheet-width on))) (max 0 left))) h
      (lambda ()
        (paint-placement! el g (placement f (on-these again)) #f tx tw tx tw #:in #f)     ; a table's first rows, which were read where it begins
        (paint-placement! el g (placement f (on-these (placement-rows p))) s tx tw tx tw)
        (for ([e (in-list edges)] #:when (or (null? (cdr kinds)) (assv (sub1 (edge-page e)) kind))) (paint-placement! el g (edge-placement e) #f tx tw tx tw #:in (and (eq? (edge-side e) 'foot) (list (cons (list 'note (edge-part e)) 'Note))))))))
  (beside el g s w h (lambda () (for-each paint-kind kinds))))

;; Draws the rows of a placement (placed-text.rkt), in the view el's look, with the selection and the carets of state s, or none for #f. tx, tw: the text's
;; column, which cuts the letters; gx, gw: where the ground of a line is that has one.
;; in: what the text stands in on a page of a PDF, as parts.rkt has it, or #f where it is no part of what is read there.
(define (paint-placement! el g placement s tx tw gx gw #:in [in '()])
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
  ;; From where to where a row is drawn: the text's column, and a table that starts before it ('table-indent) as far out as its cells are.
  (define (row-reach at)
    (define-values (from to) (values (- tx 2) (+ tx tw 2 (pad-x el))))
    (define r (placed-row-row at))
    (if (flow-line? r) (values from to)
        (for/fold ([from from] [to to]) ([c (in-list (flow-row-cells r))])
          (define b (flow-cell-bounds c))
          (define left (+ (placed-row-x at) (rect-x b)))
          (values (min from (- left 2)) (max to (+ left (rect-w b) 2))))))
  ;; What draw does, cut there and where the row is.
  (define (in-column at draw)
    (define-values (from to) (row-reach at))
    (call-with-clip g from (placed-row-top at) (- to from) (- (placed-row-bottom at) (placed-row-top at)) draw))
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
        (define part (and in (line-parts g f r (and cell (flow-row-table (flow-place-row p))) cell in)))
        (draw-flow-row-in-parts! g f r x row-y
                  (lambda ()
                    (for ([span (in-list spans)])
                      (define from (car span)) (define to (cdr span))
                      (for ([sp (in-list (flow-spans f r from to))]) (draw-look! g (+ x (car sp)) y (cdr sp) rh sel-look (fill-ground #f)))
                      ;; a line break that is selected shows as a little more than the line
                      (when (and (flow-row-last? r) (<= from (flow-row-end r)) (> to (flow-row-end r)))
                        (draw-look! g (+ x (if (flow-row-rtl? r) (- (flow-row-left r) 6) (flow-row-width r))) y 6 rh sel-look (fill-ground #f)))))
                  part (lambda () (line-letters g f r)))
        (when part (draw-links! g f r x row-y part))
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
       (define-values (left right) (row-reach at))
       (call-with-clip g (min gx left) from (- (max (+ gx gw) right) (min gx left)) (max 0 (- (min (+ row-y (flow-row-height r)) (placed-row-bottom at)) from)) (lambda () (paint-table-row at)))])))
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
        (perform #:element el #:kind 'paint #:name 'overlay over g
                 (case-lambda [(pos) (text-view-position-rect el pos)]
                              [(from to) (text-view-range-rects el from to)]))))))
