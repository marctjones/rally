#lang racket/base
;; How a list looks.
(require racket/math racket/list "../../base/geom.rkt" "../../drawing/gfx.rkt" (submod "../../drawing/gfx.rkt" recording) "../../tree/element.rkt" "../../mechanisms/layout.rkt"
         "../../runtime/element-services.rkt" "../../runtime/moving.rkt" "../../mechanisms/item-source.rkt" "../../drawing/icon.rkt"
         (only-in "../../drawing/look.rkt" text-size fit-text draw-label! draw-label-mark!) "../../paint-kit/base.rkt" "state.rkt" "kind.rkt"
         "rows.rkt" "measured.rkt" "geometry.rkt" "scroll.rkt" "selection.rkt" "headings.rkt" "../sorting.rkt")
(provide paint-list)

;; Where the mark is, in rows: the selected row, sel, or a place between rows on its way there from the one that was selected. It moves when
;; another row is selected, not when the rows' data changed around the same one.
(define (mark-place el sel)
  (define st (state el))
  (define key (property el 'selected))
  (cond
    [(or (not sel) (many? el) (not (element-frame-time el))) (set-list-state-marked! st #f) sel]
    [else
     (define was (list-state-marked st))     ; (cons key row)
     (set-list-state-marked! st (cons key sel))
     (unless (and was (or (equal? (cdr was) sel) (not (equal? (car was) key)))) (motion-value! el 'place sel))
     (motion-value el 'place sel #:part 'indicator)]))
;; The rectangle at a place between rows, from the rows that show; #f when it is among others.
(define (rect-between shown at)
  (define i (exact-floor at)) (define part (- at i))
  (define (of j) (let ([s (assv j shown)]) (and s (cdr s))))
  (define a (of i)) (define b (of (add1 i)))
  (define (mix x y) (+ x (* part (- y x))))
  (cond
    [(and a (zero? part)) a]
    [(and a b) (rect (mix (rect-x a) (rect-x b)) (mix (rect-y a) (rect-y b)) (mix (rect-w a) (rect-w b)) (mix (rect-h a) (rect-h b)))]
    [else #f]))

(define (looks-of el)
  (hasheq 'look (element-look el) 'selected (element-look el 'selected) 'hover (element-look el 'hover)
          'selected-hover (element-look el 'selected-hover) 'indicator (element-look el 'indicator) 'selected-view (element-look el 'selected-view)
          'expander (element-look el 'expander) 'detail (element-look el 'detail)
          'disabled (element-look el 'disabled)))

;; The ground, the rows, the scroll bar over them, the headings, what an empty list says, and the border.
(define (paint-list el g w h)
  (define looks (looks-of el))
  (define look (hash-ref looks 'look))
  (define bg (look-ref look 'background))
  (define radius (look-ref look 'radius 0))
  (when bg (if (> radius 0) (fill-rounded-rect! g bg 0 0 w h radius) (fill-rect! g bg 0 0 w h)))
  (define shown (shown-rects el))
  (define sel (selected-index el))
  (when (positive? (header-h el)) (as-row g el 'headings void))     ; they are read first, and drawn last
  (define (rows!) (if (tiled? el) (paint-tiles el g h looks shown sel) (paint-rows el g w h looks shown sel)))
  ;; a first row that shows in part is cut at the headings (the list's own bounds cut the last)
  (define hh (header-h el))
  (define top (rows-top el))
  (if (positive? top) (call-with-clip g 0 top w (max 0 (- h top (list-pad-of el))) rows!) (rows!))
  (paint-bar el g w)
  (note-in-view! el shown sel)
  (when (positive? hh) (paint-headings el g w hh looks))
  (when (zero? (n-rows el)) (paint-nothing el g w looks))
  (define line (look-ref look 'border))
  (cond [(not line) (void)]
        [(horizontal? el) (fill-rect! g line 0 (- h 1) w 1)]
        [(> radius 0) (stroke-rounded-rect! g line 1 0.5 0.5 (- w 1) (- h 1) radius)]
        [else (stroke-rect! g line 1 0.5 0.5 (- w 1) (- h 1))]))

;; Notes the keys of the first rows in view, and of the selected one if it is, for a change of the data that says nothing of
;; what changed: see list-view-rows.
(define (note-in-view! el shown sel)
  (define rs (list-view-rows el))
  (define top (if (pair? shown) (car (first shown)) 0))
  (define end (if (pair? shown) (add1 (car (last shown))) 0))
  (set-list-state-in-view! (state el)
                           (cons (for/list ([s (in-list shown)] [_ (in-range 6)]) (source-row-key (rows-ref rs (car s))))
                                 (and sel (<= top sel) (< sel end) (cons (property el 'selected) (- sel top))))))

(define ((from-the-start rtl? w) x width) (if rtl? (- w x width) x))

;; ---- rows -------------------------------------------------------------------------------------------

;; Every kind of list draws its rows here: the ground, the selection's mark and the focus ring are one, and what a row says is
;; laid out by its kind, a tab (paint-tab) or a line (paint-line).
(define (paint-rows el g w h looks shown sel)
  (define look (hash-ref looks 'look))
  (define rs (list-view-rows el))
  (define s (src el))
  (define radius (look-ref look 'radius 0))
  (define h? (horizontal? el))
  (define rtl? (eq? (property el 'direction) 'rtl))
  (define hover (list-state-hover (state el)))
  (define focused (and (focused? el) (not (menu? el))))
  (define icons? (and (pair? shown) (icon-column? el (car (first shown)) (add1 (car (last shown))))))
  (define mark (mark-place el sel))
  ;; ringed?: beside the ring of its row, clear of it (#438)
  (define (paint-mark rx ry rw rh [ringed? #f])
    (define start (if ringed? (+ 3 (ring-reach el)) 4))
    (define (bar! x y w h) (draw-look! g x y w h (hash-ref looks 'indicator) (fill-ground 1.5)))
    (define bw (max 0 (- rw (* 2 gap))))
    (define end (floor (/ rh 4)))
    (if h?
        (bar! (+ rx (floor (/ (- rw bw) 2))) (- rh 4) bw 3)
        (bar! (if rtl? (- w start 3) start) (+ ry end) 3 (- rh (* 2 end)))))
  ;; how much the ring of a row at y, h high, gives way at its top and its bottom to the line that is drawn round the list last (rally #423)
  (define edge (if (and (not h?) (look-ref look 'border)) 1 0))
  (define (edges-at y row-h) (values (if (<= 0 y edge) edge 0) (if (<= (- h edge) (+ y row-h) h) edge 0)))
  (define (ringed? i) (and (eqv? i sel) focused (not (heading-on el))))
  (define (paint-row i rr)
    (define r (rows-ref rs i)) (define it (source-row-item r))
    (define-values (rx ry rw rh)
      (values (if (and h? rtl?) (- w (rect-x rr) (rect-w rr)) (rect-x rr)) (rect-y rr) (rect-w rr) (rect-h rr)))
    (cond
      [(> ry h) (void)]
      [(source-separator? s it)
       (define line (look-ref look 'border))
       (when line
         (if h? (fill-rect! g line (+ rx (quotient rw 2)) (+ ry 6) 1 (- rh 12))
             (fill-rect! g line (list-pad-of el) (+ ry (quotient rh 2)) (- w (* 2 (list-pad-of el))) 1)))]
      [else
       (define on? (source-enabled? s it))
       (define sel? (selected-row? el i (source-row-key r) sel)) (define current? (eqv? i sel))
       (define hov? (and on? (eqv? i hover) (not (menu? el))))
       (define rl (hash-ref looks (cond [(not on?) 'disabled] [(and sel? (property el 'row)) 'selected-view]
                                        [(and sel? hov?) 'selected-hover] [sel? 'selected] [hov? 'hover] [else 'look])))
       (when (or (not on?) sel? hov?)
         ;; under a focus ring the ground is a pixel smaller, so that the ring shows round one of its own colour
         (define ringed (if (and sel? (not h?) (ringed? i)) 1 0))
         (draw-look! g (+ rx (if h? 0 4) ringed) (+ ry (if h? 4 2) ringed) (- rw (if h? 0 8) (* 2 ringed)) (- rh (if h? 8 4) (* 2 ringed))
                     rl (fill-ground (look-ref rl 'radius radius))))
       (when (and sel? (or (not current?) (eqv? mark sel))) (paint-mark rx ry rw rh (ringed? i)))
       (define row-ink (look-ref rl 'foreground (look-ref look 'foreground)))
       (define dim? (and on? (source-dimmed? s it)))
       (define ink (if dim? (look-ref (hash-ref looks 'disabled) 'foreground row-ink) row-ink))
       (define font (look-ref rl 'font (look-ref look 'font)))
       (as-row g el (source-row-key r)
         (lambda ()
           (if h?
               (paint-tab el g it rx rw rh font ink)
               (paint-line el g w r ry rh looks font ink icons? #:selected? sel? #:plain? (and on? (not dim?)) #:enabled? on?))))
       (when (ringed? i)
         (if h?
             (draw-ring! g el (+ rx 1) 5 (- rw 2) (- rh 10) look)
             (let-values ([(above below) (edges-at ry rh)])
               (draw-ring! g el 5 (+ ry 3 above) (- w 10) (- rh 6 above below) (hash-set look 'radius (look-ref rl 'radius radius))))))]))
  (for ([s (in-list shown)]) (paint-row (car s) (cdr s)))
  ;; on its way from one row to another
  (define between (and mark (not (eqv? mark sel)) (rect-between shown mark)))
  (when between
    (define x (rect-x between)) (define width (rect-w between))
    (paint-mark (if (and h? rtl?) (- w x width) x) (rect-y between) width (rect-h between))))

;; On a page a row is an item of a list, or a row of a table where the list has columns (rally #766). A row that is an element of the
;; program's is one by itself (root/parts.rkt).
(define (as-row g el key draw)
  (cond
    [(property el 'row) (draw)]
    [(columns el) (draw-marked! g (list 'row key) 'TR draw)]
    [else (draw-marked! g (list 'row key) 'LI (lambda () (draw-marked! g 'body 'LBody draw)))]))
(define (as-cell g el i draw #:heading? [heading? #f])
  (if (columns el) (draw-marked! g (list 'cell i) (if heading? 'TH 'TD) draw #:scope (and heading? 'column)) (draw)))
;; The icon that shows before an item's label, a check mark for one that is on and a dash for one that is mixed; or #f.
(define (icon-of s it) (or (source-icon s it) (case (source-checked s it) [(on) 'checkmark] [(mixed) 'subtract] [else #f])))

;; A tab: its icon and its label in the middle of it.
(define (paint-tab el g it rx rw rh font ink)
  (define icon-size (icon-size-of el))
  (define s (src el))
  (define direction (property el 'direction))
  (define label (source-label s it))
  (define ic (icon-of s it))
  (define-values (lw lh) (text-size label font))
  (define content (+ (exact-ceiling lw) (if ic (+ icon-size gap) 0)))
  (define cx (+ rx (floor (/ (- rw content) 2))))
  (define-values (ix lx) (if (eq? direction 'rtl)
                             (values (- (+ cx content) icon-size) cx)
                             (values cx (+ cx (if ic (+ icon-size gap) 0)))))
  (when (and ic (icon-name? ic)) (draw-icon! g ic ix (floor (/ (- rh icon-size) 2)) icon-size ink #:direction direction))
  (draw-label! g label lx (floor (/ (- rh lh) 2)) font ink))

;; A line of a list, a tree, a menu or a list box: a tree's chevron, an icon, the label, and at the end the cells of the columns or the detail.
;; Where the row has an element of its own (#:row), that shows the item, from the chevron to the end.
(define (paint-line el g w r ry rh looks font ink icons? #:selected? sel? #:plain? plain? #:enabled? on?)
  (define-values (icon-size chevron) (values (icon-size-of el) (chevron-of el)))
  (define s (src el)) (define it (source-row-item r))
  (define direction (property el 'direction))
  (define x-of (from-the-start (eq? direction 'rtl) w))
  (define inset (look-ref (hash-ref looks 'look) 'padding-x))   ; inset-of's, whose look is reckoned already: this is for each row
  (define tree? (eq? (list-view-role el) 'tree))
  (define x0 (+ inset (* indent (source-row-depth r))))
  (when (and tree? (not (eq? (source-row-kind r) 'leaf)))
    (draw-icon! g (if (eq? (source-row-kind r) 'expanded) 'chevron-down 'chevron-right)
                (x-of x0 chevron) (+ ry (quotient (- rh chevron) 2)) chevron
                (if sel? ink (look-ref (hash-ref looks 'expander) 'foreground ink)) #:direction direction))
  (unless (property el 'row)
    (define x1 (if tree? (+ x0 chevron gap) x0))
    (define ic (icon-of s it))
    (when (and icons? ic (icon-name? ic))
      (draw-icon! g ic (x-of x1 icon-size) (+ ry (quotient (- rh icon-size) 2)) icon-size ink #:direction direction))
    (define x2 (if icons? (+ x1 icon-size gap) x1))
    (define label (source-label s it))
    (define spans (and (columns el) (column-spans el w)))
    (define whole-detail (and (not spans) (source-detail s it)))
    ;; a long one leaves the label its room, up to half of the row
    (define detail
      (let ([room (- w inset x2)])
        (define (wide t) (let-values ([(tw th) (text-size t font)]) (+ (exact-ceiling tw) 24)))
        (if (and whole-detail (> (wide whole-detail) (/ room 2)))
            (fit-text whole-detail (max 0 (- room 24 (min (wide label) (quotient (exact-floor room) 2)))) font)
            whole-detail)))
    (define dw (if detail (let-values ([(dw dh) (text-size detail font)]) (+ (exact-ceiling dw) 24)) 0))
    (define label-end (if spans (+ (car (car spans)) (cdr (car spans)) (- gap)) (- w inset dw)))
    (define shown (fit-text label (max 0 (- label-end x2)) font))
    (define-values (tw th) (text-size shown font))
    (define in (if spans (aligned (car (columns el)) (- label-end x2) tw) 0))
    (define lx (x-of (+ x2 in) tw)) (define ly (+ ry (floor (/ (- rh th) 2))))
    (as-cell g el 0 (lambda () (draw-label! g shown lx ly font ink)))
    (define mark (and (property el 'show-mnemonics) (source-mnemonic s it)))
    (when (and mark (< mark (string-length label)) (equal? shown label)) (draw-label-mark! g label mark lx ly font ink))
    (define quiet-ink (look-ref (hash-ref looks 'detail) 'foreground ink))
    (when spans
      (define cell-ink (if (and plain? (not sel?)) quiet-ink ink))
      (for ([c (in-list (source-cells s it))] [span (in-list (cdr spans))] [column (in-list (cdr (columns el)))] [i (in-naturals 1)])
        (define cs (fit-text c (max 0 (- (cdr span) gap)) font))
        (define-values (cw ch) (text-size cs font))
        (as-cell g el i (lambda () (draw-label! g cs (x-of (+ (car span) (aligned column (- (cdr span) gap) cw)) cw) (+ ry (floor (/ (- rh ch) 2))) font cell-ink)))))
    (when detail
      (define-values (sw sh) (text-size detail font))
      (draw-label! g detail (x-of (- w inset sw) sw) (+ ry (floor (/ (- rh sh) 2))) font (if (and on? (not sel?)) quiet-ink ink)))))

;; Tiles (#:tile-size): the ground of one that is chosen or under the pointer, with a line round a chosen one in the colour of the
;; selection's mark, and what it says in the middle: the icon, and under it the label and the detail. With #:row its element says it.
(define tile-gap 2)       ; a tile's ground from the edges of its box
(define tile-icon 32)
(define (paint-tiles el g h looks shown sel)
  (define rs (list-view-rows el)) (define s (src el))
  (define look (hash-ref looks 'look))
  (define radius (look-ref look 'radius 0))
  (define mark (look-ref (hash-ref looks 'indicator) 'background (look-ref look 'foreground)))
  (define hover (list-state-hover (state el)))
  (for ([one (in-list shown)])
    (define-values (i box) (values (car one) (cdr one)))
    (define r (rows-ref rs i)) (define it (source-row-item r))
    (define-values (x y tw th) (values (+ (rect-x box) tile-gap) (+ (rect-y box) tile-gap) (- (rect-w box) (* 2 tile-gap)) (- (rect-h box) (* 2 tile-gap))))
    (define on? (source-enabled? s it))
    (define sel? (selected-row? el i (source-row-key r) sel))
    (define hov? (and on? (eqv? i hover)))
    (define rl (hash-ref looks (cond [(not on?) 'disabled] [(and sel? (property el 'row)) 'selected-view]
                                     [(and sel? hov?) 'selected-hover] [sel? 'selected] [hov? 'hover] [else 'look])))
    (define round (look-ref rl 'radius radius))
    (when (or (not on?) sel? hov?) (draw-look! g x y tw th rl (fill-ground round)))
    (define ring? (and (eqv? i sel) (focused? el)))
    (when (and sel? (not ring?)) (stroke-rounded-rect! g mark 1 (+ x 0.5) (+ y 0.5) (- tw 1) (- th 1) round))
    (unless (property el 'row)
      (define row-ink (look-ref rl 'foreground (look-ref look 'foreground)))
      (define dim? (and on? (source-dimmed? s it)))
      (define ink (if dim? (look-ref (hash-ref looks 'disabled) 'foreground row-ink) row-ink))
      (define quiet-ink (if (and on? (not sel?)) (look-ref (hash-ref looks 'detail) 'foreground ink) ink))
      (as-row g el (source-row-key r) (lambda () (paint-tile el g it x y tw th (look-ref rl 'font (look-ref look 'font)) ink quiet-ink))))
    (when ring? (draw-ring! g el (+ x 1) (+ y 1) (- tw 2) (- th 2) (hash-set look 'radius round)))))
(define (paint-tile el g it x y w h font ink quiet-ink)
  (define s (src el))
  (define ic (let ([ic (icon-of s it)]) (and ic (icon-name? ic) ic)))
  (define room (max 0 (- w (* 2 gap))))
  (define lines (for/list ([t (in-list (list (source-label s it) (source-detail s it)))] [c (in-list (list ink quiet-ink))] #:when t) (cons (fit-text t room font) c)))
  (define-values (_w line) (text-size "Mg" font))
  (define high (+ (if ic (+ tile-icon gap) 0) (* line (length lines))))
  (call-with-clip g x y w h
    (lambda ()
      (define top (+ y (max gap (floor (/ (- h high) 2)))))
      (when ic (draw-icon! g ic (+ x (floor (/ (- w tile-icon) 2))) top tile-icon ink #:direction (property el 'direction)))
      (for ([l (in-list lines)] [k (in-naturals)])
        (define-values (tw th) (text-size (car l) font))
        (draw-label! g (car l) (+ x (floor (/ (- w tw) 2))) (+ top (if ic (+ tile-icon gap) 0) (floor (* k line))) font (cdr l))))))

;; ---- headings, and an empty list --------------------------------------------------------------------

(define (paint-headings el g w hh looks)
  (define look (hash-ref looks 'look))
  (define font (look-ref look 'font))
  (define x-of (from-the-start (eq? (property el 'direction) 'rtl) w))
  (define ink (look-ref (hash-ref looks 'detail) 'foreground (look-ref look 'foreground)))
  (for ([c (in-list (columns el))] [span (in-list (column-spans el w))] [i (in-naturals)])
    (define mark (sorted-mark el i))      ; after the heading
    (define mark-w (if mark (+ (chevron-of el) 4) 0))
    (define t (fit-text (car c) (max 0 (- (cdr span) gap mark-w)) font))
    (define-values (cw ch) (text-size t font))
    (define x (+ (car span) (aligned c (- (cdr span) gap) (+ cw mark-w))))
    (as-row g el 'headings (lambda () (as-cell g el i #:heading? #t (lambda () (draw-label! g t (x-of x cw) (floor (/ (- hh ch) 2)) font ink)))))
    (when mark
      (draw-icon! g mark (x-of (+ x cw 4) (chevron-of el)) (floor (/ (- hh (chevron-of el)) 2)) (chevron-of el) ink))
    (when (and (focused? el) (eqv? i (heading-on el)))
      (draw-ring! g el (- (x-of (car span) (cdr span)) 4) 4 (- (cdr span) 2) (- hh 8) look)))
  (define line (look-ref look 'border #f))
  (when line (fill-rect! g line 0 (- hh 1) w 1)))

;; What a list with no rows says, in the place of the first.
(define (paint-nothing el g w looks)
  (define nothing (said-of-none el))
  (when nothing
    (define look (hash-ref looks 'look))
    (define font (look-ref look 'font)) (define inset (inset-of el))
    (define t (fit-text nothing (max 0 (- w (* 2 inset))) font))
    (define-values (ew eh) (text-size t font))
    (draw-label! g t ((from-the-start (eq? (property el 'direction) 'rtl) w) inset ew) (+ (rows-top el) (floor (/ (- (row-h el) eh) 2))) font
                (look-ref (hash-ref looks 'detail) 'foreground (look-ref look 'foreground)))))
