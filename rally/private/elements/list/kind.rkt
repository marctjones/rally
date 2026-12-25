#lang racket/base
;; What kind of list it is, and what that and its properties say of its shape: the role, the height of a usual row, the columns.
;; A menu, a tab strip and a list box are the measured kinds: they show every row, each measured (measured.rkt); a list and a tree show
;; those in view (rows.rkt, geometry.rkt).
(require racket/contract/base "../../tree/element.rkt" "../../mechanisms/item-source.rkt" "../../paint-kit/base.rkt")
(provide indent-of chevron-of icon-of-size gap-of pad-of sep-h src list-view-role horizontal? menu? row-h column/c columns aligned header-h inset-of
  column-spans measured? content-height? shown-changed many?)

;; Its measures, the theme's: a tree's step to the right for a level, a chevron, an icon and the gap after either, what is above a menu's rows and
;; beside a strip's tabs, and a separator's height.
(define (indent-of el) (metric el 'list-indent))
(define (chevron-of el) (metric el 'chevron-size))
(define (icon-of-size el) (metric el 'icon-size))
(define (gap-of el) (metric el 'icon-gap))
(define (pad-of el) (metric el 'list-pad))
(define (sep-h el) (metric el 'separator-height))
(define (src el) (property el 'source))
(define (list-view-role el)
  (or (property el 'role) (if (source-tree? (src el)) 'tree 'list)))
(define (horizontal? el) (eq? (list-view-role el) 'tab-list))
(define (menu? el) (eq? (list-view-role el) 'menu))
(define (row-h el)
  (define asked (property el 'row-height))
  (or (and (real? asked) asked)
      (+ (look-ref (element-look el) 'control-height 24) (if (menu? el) (metric el 'menu-row-room) 0))))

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
(define (inset-of el) (look-ref (element-look el) 'padding-x))   ; a row's text from the list's sides
(define (column-spans el w)
  (define inset (inset-of el))
  (define cs (columns el))
  (define fixed (for/sum ([c (in-list cs)]) (or (cadr c) 0)))
  (define flex (max 1 (for/sum ([c (in-list cs)]) (if (cadr c) 0 1))))
  (define avail (max 0 (- w (* 2 inset) fixed)))
  (for/fold ([x inset] [acc '()] #:result (reverse acc)) ([c (in-list cs)])
    (define cw (or (cadr c) (/ avail flex)))
    (values (+ x cw) (cons (cons x cw) acc))))

;; Measured rows: every row's start and extent along the axis, for a menu, a tab strip and a choice's list, which show
;; every row. #f for a list or a tree, which shows those in view.
(define (measured? el) (or (horizontal? el) (menu? el) (eq? (list-view-role el) 'list-box)))

;;
;;   #:row-height   a number: every row's; #f: the style's control-height
;;                  (lambda (item) ...): each row's own
;;                  'content: each row's element (#:row) says, laid out at the width the row has
;; and a separator is as high as the theme's metric separator-height. Where the list is scrolled to is kept by row: the first row in view, and
;; how much of it is above the view, in pixels and parts of one (a trackpad moves by less than a pixel at a
;; time). So a height that changes elsewhere, or rows put in above, leave the same row at the top; and every place is
;; found by walking from there (base/row-scroll.rkt), so only rows in view or passed on the way are asked how high
;; they are. A row that is 'content high is known by laying out its element, so there the layout does the walking:
;; what moves the list waits for it, and the rows in view are the ones it placed.
(define (content-height? el) (and (eq? (property el 'row-height) 'content) (not (measured? el))))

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
