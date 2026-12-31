#lang racket/base
;; What kind of list it is, and what that and its properties say of its shape: the role, the height of a usual row, the columns.
;; A menu, a tab strip and a list box are the measured kinds: they show every row, each measured (measured.rkt); a list and a tree show
;; those in view (rows.rkt, geometry.rkt).
(require racket/contract/base racket/math "../../tree/element.rkt" "../../mechanisms/item-source.rkt" "../../paint-kit/base.rkt"
         (only-in "../../drawing/look.rkt" text-size) (only-in "../../drawing/theme.rkt" theme-metric)
         (only-in "../../runtime/element-services.rkt" element-theme) (only-in "state.rkt" state list-state-across list-state-usual-height set-list-state-usual-height!))
(provide indent chevron-of icon-size-of gap detail-gap text-width sep-h tab-pad src list-view-role horizontal? menu? row-h column/c columns aligned header-h inset-of
  column-spans measured? content-height? tiled? tile-size-of across lines-of line-h tiles-across shown-changed many? list-pad-of rows-top)

(define indent 16)
(define gap 6)
(define detail-gap 24)     ; at least this between a row's label and its detail
(define (text-width s font) (let-values ([(w _h) (text-size s font)]) (exact-ceiling w)))
(define sep-h 9)
(define tab-pad 12)
(define (src el) (property el 'source))
(define (list-view-role el)
  (or (property el 'role) (if (source-tree? (src el)) 'tree 'list)))
(define (horizontal? el) (eq? (list-view-role el) 'tab-list))
(define (menu? el) (eq? (list-view-role el) 'menu))
(define (theme-n el k) (theme-metric (element-theme el) k))
(define (icon-size-of el) (theme-n el 'icon-size))
(define (chevron-of el) (round (* 3/4 (icon-size-of el))))   ; a branch's arrow, and a sorted column's
(define (list-pad-of el) (theme-n el 'list-pad))
(define (row-h el)
  (define asked (property el 'row-height))
  (if (real? asked) asked (usual-height el)))
;; By the theme and the font. It is asked for many times a frame and measures a line, so it is kept for as long as the look and the theme are
;; the same objects (element-look and element-theme give those until something in them changes).
(define (usual-height el)
  (define look (element-look el))
  (define theme (element-theme el))
  (define in-menu? (menu? el))
  (define known (list-state-usual-height (state el)))
  (cond
    [(and known (eq? look (vector-ref known 0)) (eq? theme (vector-ref known 1)) (eq? in-menu? (vector-ref known 2))) (vector-ref known 3)]
    [else
     (define h (look-ref look 'control-height))
     (define pad (theme-metric theme 'list-row-pad))
     (define height
       (if in-menu?
           (+ h (* 2 pad))
           (let-values ([(_w line) (text-size "Mg" (look-ref look 'font))]) (max h (+ (exact-ceiling line) (* 2 pad))))))
     (set-list-state-usual-height! (state el) (vector look theme in-menu? height))
     height]))

;; Columns: #f, or a list of (list heading width) or (list heading width align), the first the label's, the rest the
;; source's cells; a width of #f takes what the fixed ones leave. align is 'start, 'center or 'end, for a heading and
;; what is under it (rally #304). A heading row shows when any heading is
;; non-empty (a plain list only).
(define column/c
  (let ([width/c (or/c #f (>/c 0))])
    (or/c (list/c string? width/c) (list/c string? width/c (or/c 'start 'center 'end)))))
(define (columns el) (and (not (measured? el)) (property el 'columns)))
(define (column-align c) (if (pair? (cddr c)) (caddr c) 'start))
(define (aligned c room used)          ; how far in something so wide starts
  (case (column-align c) [(start) 0] [(center) (max 0 (floor (/ (- room used) 2)))] [else (max 0 (- room used))]))
(define (header-h el)
  (define cs (columns el))
  (if (and cs (for/or ([c (in-list cs)]) (positive? (string-length (car c))))) (row-h el) 0))
;; Where the rows start: below the headings, and the list's own pad.
(define (rows-top el)
  (cond [(horizontal? el) 0]
        [(measured? el) (list-pad-of el)]
        [else (+ (header-h el) (list-pad-of el))]))
(define (inset-of el) (look-ref (element-look el) 'padding-x))   ; a row's text from the list's sides
;; A column without a width has what the others leave, but not less than this: fixed columns wider than the list run past its end,
;; rather than leave no room for the names (rally #632).
(define (least-column el) (if (eq? (list-view-role el) 'tree) 120 80))   ; a tree's names have an arrow and an icon before them
(define (column-spans el w)
  (define inset (inset-of el))
  (define cs (columns el))
  (define fixed (for/sum ([c (in-list cs)]) (or (cadr c) 0)))
  (define flex (max 1 (for/sum ([c (in-list cs)]) (if (cadr c) 0 1))))
  (define inner (max 0 (- w (* 2 inset))))
  (define open-width (max (/ (- inner fixed) flex) (min (least-column el) (/ inner flex))))
  (for/fold ([x inset] [acc '()] #:result (reverse acc)) ([c (in-list cs)])
    (define cw (or (cadr c) open-width))
    (values (+ x cw) (cons (cons x cw) acc))))

;; Measured rows: every row's start and extent along the axis, for a menu, a tab strip and a choice's list, which show
;; every row. #f for a list or a tree, which shows those in view.
(define (measured? el) (or (horizontal? el) (menu? el) (eq? (list-view-role el) 'list-box)))

;;
;;   #:row-height   a number: every row's; #f: the style's control-height
;;                  (lambda (item) ...): each row's own
;;                  'content: each row's element (#:row) says, laid out at the width the row has
;; and a separator is sep-h high. Where the list is scrolled to is kept by row: the first row in view, and
;; how much of it is above the view, in pixels and parts of one (a trackpad moves by less than a pixel at a
;; time). So a height that changes elsewhere, or rows put in above, leave the same row at the top; and every place is
;; found by walking from there (base/row-scroll.rkt), so only rows in view or passed on the way are asked how high
;; they are. A row that is 'content high is known by laying out its element, so there the layout does the walking:
;; what moves the list waits for it, and the rows in view are the ones it placed.
(define (content-height? el) (and (eq? (property el 'row-height) 'content) (not (measured? el))))

;; Tiles (rally #640): with #:tile-size, (cons width height), the rows are shown as tiles beside each other, as many as there is room for, and
;; then in the next line. The lines are what scrolls, all of one height; everything else goes by the item, as in a list. The width is the
;; least: the tiles of a line share its width. How many go across is found by the layout (tiles-across) and holds until the next one.
(define (tiled? el) (and (property el 'tile-size) (not (measured? el))))
(define (tile-size-of el) (property el 'tile-size))
(define (tiles-across el w)
  (max 1 (exact-floor (/ (- w (* 2 (inset-of el))) (car (tile-size-of el))))))
(define (across el) (if (tiled? el) (list-state-across (state el)) 1))
(define (lines-of el n) (ceiling (/ n (across el))))
(define (line-h el) (if (tiled? el) (cdr (tile-size-of el)) (row-h el)))

;; What a change of the rows in view, or of which is selected, asks for: a list whose rows are elements
;; (#:row) has them made and placed by its layout.
(define (shown-changed el) (if (property el 'row) '(measure paint accessibility) '(paint accessibility)))

;;   #:selection 'one (the default) or 'many
;;   #:selected stays the key of the current row: the one the keyboard moves and assistive technology calls active
;;   #:selected-keys, with 'many: an immutable set of keys, the rows chosen; #:on-select-keys hears the new set
;; A click chooses one row and is the anchor; the shortcut modifier with a click adds or takes away a row; Shift with
;; a click or a key that moves chooses from the anchor to the row; the shortcut modifier with A chooses every row
;; that can be chosen; Space adds or takes away the current row. A row's "selected" (how it is drawn, what #:row's
;; function and assistive technology are told) is: in the set, with 'many; the current row, with 'one.
(define (many? el) (and (eq? (property el 'selection) 'many) (not (measured? el))))
