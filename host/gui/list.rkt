#lang racket/base
;; The list and the tabs (docs/TEXT-ENGINE-DESIGN.md §8, "The chrome"), replacing racket/gui's
;; list-box% (one column, one selection) and tab-panel%'s row of tabs, as controls on control.rkt.
;;
;; The list: rows on the painted lists' metrics (ui/layout.rkt: list-row-pad, list-pad, list-inset),
;; the selection a `selection` fill with the accent marker at its left as in the Library, hover a
;; `line-highlight` fill, keyboard focus a 2 px accent ring just inside its edge. It scrolls by whole
;; rows, so no row is cut by the edge and no text is drawn under a clip (look.rkt says why); a thin
;; bar at the right says where the view is when the rows overflow. Callback events: 'list-box when
;; the selection changes by click or key, 'list-box-dclick on Return or a double click.
;; Two things a panel's rows need (step 5, ui/panel-view.rkt), both off unless asked for: a depth per
;; row (a tree's children indented by list-indent under their parent), and Select All (every row
;; drawn selected, so Copy copies them all).
;;
;; The tabs: one row of labels, the selected one in `text` over a 2 px accent bar, the others in
;; `text-2`, on a 1 px rule; Left and Right move between them. Callback event: 'tab-panel. It is the
;; row only: what each tab shows is the caller's (frame.rkt's document tabs keep their own panel).
(require racket/class racket/gui/base racket/list racket/math
         "../../gfx.rkt" "../../look.rkt" "control.rkt")
(provide list-control% draw-list list-row-height list-visible-rows column-layout
         tabs-control% draw-tabs tabs-layout)

;; ---- the list -----------------------------------------------------------------------------------

(define (list-row-height) (+ (exact-ceiling (text-height)) (* 2 (list-row-pad))))
(define bar-room 6)                 ; the scroll bar's lane at the right
(define column-gap 8)               ; between a column's text and the next column's
(define default-column-width 120)   ; a column after the first, unless the list is told otherwise

;; How many whole rows fit in a list h high (inside its 1 px border and list-pad). A list with a
;; header row has one row less.
(define (list-visible-rows h #:header? [header? #f])
  (max 1 (quotient (- h 2 (if header? (list-row-height) 0) (* 2 list-pad)) (list-row-height))))

;; A row is a string (a list of one column) or a list of strings, one per column; short rows are
;; padded with "".
(define (->row x) (if (list? x) x (list x)))
(define (cell row k) (if (< k (length row)) (list-ref row k) ""))

;; Where each column's text goes in a list w wide with `ncols` columns: a list of (list x text-w).
;; Columns after the first have the widths in `fixed` (default 120 each) and sit against the right
;; edge; the first takes what is left. `overflow?`: the scroll bar's lane is kept free.
(define (column-layout w ncols fixed overflow?)
  (define right (- w list-inset (if overflow? bar-room 0)))
  (define widths (for/list ([k (in-range 1 ncols)])
                   (if (< (sub1 k) (length fixed)) (list-ref fixed (sub1 k)) default-column-width)))
  (define xs (let loop ([ws (reverse widths)] [x right] [acc '()])
               (if (null? ws) acc (loop (cdr ws) (- x (car ws)) (cons (- x (car ws)) acc)))))
  (define first-end (if (null? xs) right (max (+ list-inset 40) (car xs))))
  (cons (list list-inset (max 0 (- first-end list-inset (if (null? xs) 0 column-gap))))
        (for/list ([x (in-list xs)] [cw (in-list widths)]) (list x (max 0 (- cw column-gap))))))

;; items: strings or lists of strings (rows). top: the first row shown. selection, hover: row
;; indexes or #f. columns: header labels, or #f for no header. fixed: the widths of the columns
;; after the first.
;; depths: each row's depth (indent of its first column), or #f. all?: every row drawn selected.
(define (draw-list g0 w h items top selection hover st #:empty [empty #f] #:columns [columns #f] #:fixed [fixed '()]
                   #:depths [depths #f] #:all? [all? #f] #:dimmed [dimmed #f])
  (define g (->gfx g0))
  (gfx-set-smoothing! g 'aligned)
  (define on? (cstate-enabled? st))
  (draw-box! g 0 0 w h #:fill 'surface #:line 'stroke #:radius 0)
  (define rh (list-row-height))
  (define n (length items))
  (define header-h (if columns rh 0))
  (define shown (list-visible-rows h #:header? (and columns #t)))
  (define overflow? (> n shown))
  (define ncols (if columns (length columns) (for/fold ([m 1]) ([r (in-list items)]) (max m (length (->row r))))))
  ;; the scroll bar's lane is always kept, so the columns do not shift when a filter makes the rows
  ;; overflow (or stop overflowing)
  (define cols (column-layout w ncols fixed #t))
  (define rows-top (+ 1 header-h list-pad))
  (when columns
    (for ([s (in-list columns)] [c (in-list cols)])
      (define t (fit-text g s (cadr c) control-bold-font))
      (define-values (tw th) (text-size g t control-bold-font))
      (draw-text! g t (car c) (floor (+ 1 (/ (- rh th) 2))) control-bold-font (ink (if on? 'text-2 'text-disabled))))
    (fill-rect! g (ink 'stroke) 1 rh (- w 2) 1))
  (for ([r (in-list (drop items (min top n)))] [i (in-naturals top)] #:break (>= (- i top) shown))
    (define y (+ rows-top (* (- i top) rh)))
    (cond
      [(or all? (eqv? i selection))
       (fill-rect! g (ink (if on? 'selection 'line-highlight)) 1 y (- w 2) rh)
       (when on? (fill-rect! g (ink 'accent) 1 y list-marker rh))]
      [(and on? (eqv? i hover)) (fill-rect! g (ink 'line-highlight) 1 y (- w 2) rh)])
    (define row (->row r))
    (define indent (if (and depths (< i (length depths))) (* list-indent (list-ref depths i)) 0))
    (for ([c (in-list cols)] [k (in-naturals)])
      (define in (if (= k 0) indent 0))
      (define t (fit-text g (cell row k) (max 0 (- (cadr c) in))))
      (define-values (tw th) (text-size g t))
      (draw-text! g t (+ (car c) in) (floor (+ y (/ (- rh th) 2))) control-font
                  (if (and dimmed (< i (length dimmed)) (list-ref dimmed i)) (ink 'text-disabled) (text-ink st)))))
  (when (and empty (zero? n))
    (define-values (tw th) (text-size g empty))
    (draw-text! g (fit-text g empty (- w (* 2 list-inset))) list-inset (+ rows-top (/ (- rh th) 2))
                control-font (ink 'text-2)))
  (when overflow?
    (define track-y rows-top) (define track-h (- h 1 rows-top list-pad))
    (define bar-h (max 12 (* track-h (/ shown n))))
    (define bar-y (+ track-y (* (- track-h bar-h) (/ top (max 1 (- n shown))))))
    (draw-box! g (- w 1 bar-room -1) bar-y 3 bar-h #:fill 'stroke #:line #f #:radius 1.5))
  (when (and on? (cstate-focused? st))
    (define inset (/ focus-width 2))
    (stroke-rect! g (ink 'accent) focus-width inset inset (- w focus-width) (- h focus-width))))

(define dclick-ms 500)

(define list-control%
  (class control%
    ;; choices: rows, as `draw-list` takes them. columns: header labels (a header row is drawn) or
    ;; #f. fixed: widths of the columns after the first.
    (init [choices '()] [selection #f] [min-width 120] [min-height 80] [empty #f]
          [columns #f] [fixed '()] [horiz-margin 0]
          [stretchable-width #t] [stretchable-height #t])
    (define items (map ->row choices))
    (define depths #f)                  ; each row's depth, or #f (no indents)
    (define dimmed #f)                  ; per row, #t = drawn in the disabled ink (a command that does not apply), or #f
    (define all? #f)                    ; Select All: every row drawn selected
    (define sel selection)
    (define empty-text empty)
    (define header (and columns #t))
    (define column-labels columns)
    (define fixed-widths fixed)
    (define top 0)
    (define hover-row #f)
    (define last-click #f)              ; (cons row ms) of the last click, for a double click
    (super-new [min-width min-width] [min-height min-height]
               [stretchable-width stretchable-width] [stretchable-height stretchable-height]
               [horiz-margin horiz-margin])
    (inherit refresh fire! get-height has-focus? focus)

    (define/public (get-selection) sel)
    ;; As list-box%'s: no callback; the row is scrolled into view.
    (define/public (set-selection i) (set! all? #f) (set! sel i) (reveal!) (refresh))
    ;; Select All, quietly: every row drawn selected until the selection is set or changes.
    (define/public (select-all!) (unless (null? items) (set! all? #t) (refresh)))
    (define/public (all-selected?) all?)
    (define/public (get-empty) empty-text)
    (define/public (set-dimmed! flags) (set! dimmed flags) (refresh))
    (define/public (dimmed-row? i) (and dimmed (< i (length dimmed)) (list-ref dimmed i) #t))
    (define/public (get-depth i) (if depths (list-ref depths i) 0))
    (define/public (get-number) (length items))
    ;; The first column's text, as list-box%'s get-string; get-row has every column's.
    (define/public (get-string i) (car (list-ref items i)))
    (define/public (get-row i) (list-ref items i))
    (define/public (get-string-selection) (and sel (get-string sel)))
    (define/public (get-top-row) top)
    ;; New rows; `ds`, each row's depth (or #f for none).
    (define/public (set choices [ds #f])
      (set! items (map ->row choices))
      (set! depths ds)
      (set! dimmed #f)
      (set! all? #f)
      (set! sel (and sel (< sel (length items)) sel))
      (set! hover-row #f)
      (set! top (min top (max-top)))
      (refresh))
    (define/public (append s) (set (append* items (list (list s))) (and depths (append* depths (list (list 0))))))
    (define/public (clear) (set! sel #f) (set '()))

    (define (shown) (list-visible-rows (get-height) #:header? header))
    (define (max-top) (max 0 (- (length items) (shown))))
    (define (rows-top) (+ 1 (if header (list-row-height) 0) list-pad))
    (define (reveal!)
      (when sel
        (cond [(< sel top) (set! top sel)]
              [(>= sel (+ top (shown))) (set! top (- sel (shown) -1))]))
      (set! top (max 0 (min top (max-top)))))
    (define (row-at y)
      (define i (+ top (quotient (- y (rows-top)) (list-row-height))))
      (and (>= y (rows-top)) (< -1 i (length items)) (< (- i top) (shown)) i))

    (define (choose! i)
      (unless (and (eqv? i sel) (not all?)) (set! all? #f) (set! sel i) (reveal!) (refresh) (fire! 'list-box)))

    (define/override (hit? x y) (and (row-at y) #t))
    (define/override (handle-mouse e)
      (case (send e get-event-type)
        [(motion enter)
         (define r (row-at (send e get-y)))
         (unless (eqv? r hover-row) (set! hover-row r) (refresh))
         #f]
        [(leave) (set! hover-row #f) (refresh) #f]
        [(left-down)
         (unless (has-focus?) (focus))
         (define r (row-at (send e get-y)))
         (define t (current-inexact-milliseconds))
         (when r
           (choose! r)
           (when (and last-click (eqv? (car last-click) r) (< (- t (cdr last-click)) dclick-ms))
             (fire! 'list-box-dclick)))
         (set! last-click (and r (cons r t)))
         #t]
        [else #f]))

    (define/override (handle-key e)
      (define n (length items))
      (define (go i) (when (positive? n) (choose! (max 0 (min (sub1 n) i)))) #t)
      (case (send e get-key-code)
        [(up) (go (if sel (sub1 sel) 0))]
        [(down) (go (if sel (add1 sel) 0))]
        [(home) (go 0)]
        [(end) (go (sub1 n))]
        [(prior) (go (- (or sel 0) (shown)))]
        [(next) (go (+ (or sel 0) (shown)))]
        [(wheel-up) (set! top (max 0 (sub1 top))) (refresh) #t]
        [(wheel-down) (set! top (min (max-top) (add1 top))) (refresh) #t]
        [(#\return #\newline numpad-enter) (if sel (begin (fire! 'list-box-dclick) #t) #f)]
        [else #f]))

    (define/override (on-size w h) (reveal!) (refresh))
    (define/override (draw-control g w h st)
      (draw-list g w h items top sel hover-row st #:empty empty-text #:columns column-labels #:fixed fixed-widths
                 #:depths depths #:all? all? #:dimmed dimmed))))

;; ---- the tabs -----------------------------------------------------------------------------------

(define tab-pad-x 12)
(define tabs-height 30)

;; Each tab's (list x w), from the left, after a focus-margin.
(define (tabs-layout labels)
  (define g (measure-gfx))
  (for/fold ([x focus-margin] [acc '()] #:result (reverse acc)) ([s (in-list labels)])
    (define w (+ (* 2 tab-pad-x) (exact-ceiling (let-values ([(w h) (text-size g s)]) w))))
    (values (+ x w) (cons (list x w) acc))))

(define (draw-tabs g0 w h labels selection hover st)
  (define g (->gfx g0))
  (gfx-set-smoothing! g 'aligned)
  (define on? (cstate-enabled? st))
  (fill-rect! g (ink 'stroke) 0 (- h 1) w 1)
  (for ([s (in-list labels)] [r (in-list (tabs-layout labels))] [i (in-naturals)])
    (define x (car r)) (define tw (cadr r))
    (define-values (lw lh) (text-size g s))
    (define role (cond [(not on?) 'text-disabled] [(eqv? i selection) 'text] [(eqv? i hover) 'text] [else 'text-2]))
    (draw-text! g s (+ x tab-pad-x) (floor (/ (- h 1 lh) 2)) control-font (ink role))
    (when (eqv? i selection)
      (fill-rect! g (ink (if on? 'accent 'text-disabled)) x (- h 3) tw 2))
    (when (and on? (eqv? i selection) (cstate-focused? st))
      (draw-focus-ring! g (+ x 1) focus-margin (- tw 2) (- h 3 (* 2 focus-margin)) #:radius radius-sm))))

(define tabs-control%
  (class control%
    (init [choices '()] [selection 0])
    (define labels choices)
    (define sel (if (null? labels) #f selection))
    (define hover-tab #f)
    (super-new [min-height tabs-height] [stretchable-width #t]
               [min-width (max 1 (+ focus-margin (for/sum ([r (tabs-layout labels)]) (cadr r))))])
    (inherit refresh fire! min-width)

    (define/public (get-selection) sel)
    (define/public (set-selection i) (set! sel i) (refresh))
    (define/public (get-number) (length labels))
    (define/public (get-item-label i) (list-ref labels i))
    (define/public (set choices)
      (set! labels choices)
      (set! sel (cond [(null? labels) #f] [(and sel (< sel (length labels))) sel] [else 0]))
      (min-width (max 1 (+ focus-margin (for/sum ([r (tabs-layout labels)]) (cadr r)))))
      (refresh))
    (define/public (append s) (set (append* labels (list (list s)))))

    (define (tab-at x)
      (for/first ([r (in-list (tabs-layout labels))] [i (in-naturals)]
                  #:when (and (>= x (car r)) (< x (+ (car r) (cadr r)))))
        i))
    (define (choose! i) (unless (eqv? i sel) (set! sel i) (refresh) (fire! 'tab-panel)))

    (define/override (hit? x y) (and (tab-at x) #t))
    (define/override (handle-mouse e)
      (case (send e get-event-type)
        [(motion enter) (define t (tab-at (send e get-x)))
                        (unless (eqv? t hover-tab) (set! hover-tab t) (refresh)) #f]
        [(leave) (set! hover-tab #f) (refresh) #f]
        [(left-down) (define t (tab-at (send e get-x))) (when t (choose! t)) #f]
        [else #f]))
    (define/override (handle-key e)
      (define n (length labels))
      (case (send e get-key-code)
        [(left) (when (and sel (> sel 0)) (choose! (sub1 sel))) #t]
        [(right) (when (and sel (< sel (sub1 n))) (choose! (add1 sel))) #t]
        [(home) (when (positive? n) (choose! 0)) #t]
        [(end) (when (positive? n) (choose! (sub1 n))) #t]
        [else #f]))
    (define/override (draw-control g w h st) (draw-tabs g w h labels sel hover-tab st))))
