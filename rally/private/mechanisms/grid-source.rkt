#lang racket/base
;; Grid sources and selections (layer 2; design §11 and §12 M7, "the data grid"): the data protocol a
;; grid view reads, and the values it reports. Like an item source (item-source.rkt), a grid source
;; says what the cells are and holds no view state: the view keeps the scroll, the selection and the
;; column widths, and asks the source only for the cells in view, so a million rows cost what thirty
;; do. The source's procedures read the application's data as it is now. A source whose data changes says so
;; as items do (items.rkt): its #:revision is a signal that changes when the data did, and every view over the
;; source follows it. A grid is positional: a cell is (row, column) and a selection stays at its indexes when
;; rows come and go, so a source has no keys and tells no finer change (rally #110).
;;
;;   (grid-source #:rows (-> n) #:columns (-> n) #:cell (row col -> string)
;;                #:cell-edit-text (row col -> string) what a cell is edited from, where that is not the text it shows, as a
;;                                                     date shown long and typed short; default #:cell
;;                #:column-label (col -> string)       default A, B, ... Z, AA, AB, ... (column-letters)
;;                #:row-label (row -> string)          default 1, 2, 3, ...
;;                #:cell-kind (row col -> kind)        'plain, 'header (a header row's cell, drawn in a
;;                                                     medium weight), 'row-header (shaded like a header)
;;                                                     or 'section (a full-width band)
;;                #:align (row col -> 'start, 'center or 'end)
;;                #:editable? (row col -> boolean)
;;                #:presents (row col -> value)        the value a cell stands for, opaque to Rally; default #f
;;                #:cell-style (row col -> cell-style or #f)   how a cell looks besides its kind; default none
;;                #:cell-drawing (row col -> cell-drawing or #f)   what a program draws in a cell; default none
;;                #:merges (range -> list of ranges)   the merged ranges that touch a range; default none. Two never overlap
;;                #:loading? (row col -> boolean)      a cell whose text is still to come: assistive technology is told so.
;;                                                     Its text is what #:cell gives meanwhile, as ""
;;                #:revision signal)                   changes when the data did; none for data that never changes
;;   (cell-style #:text (text-style ...) #:fill 'accent-soft #:wrap? #t #:vertical-align 'top
;;               #:overflow? #t #:border (cell-border #:bottom (cell-line)) #:indent 12 #:whole? #t #:mark (cell-mark "Has a comment"))
;;       text: weight, slant, colour, size, lines under and through. A colour is a theme's role or a colour. All that is in
;;       one is symbols, numbers, strings, booleans and colours, so that it can be sent as data (rally #407).
;;       To the left, the middle or the right is #:align's.
;;       #:overflow? lets text that does not wrap run over empty neighbours, in the direction of #:align, up to the next
;;       cell with content (rally #485). The cell stays one cell for selection and editing.
;;       #:indent is how much further in than usual the text begins, at the side it is aligned to (rally #515); a centered one has none.
;;       #:whole? is for a number, which must not be shortened: its text is all there on one line, or else the cell is full of #.
;;       #:mark is a cell-mark: a small triangle in the cell's corner, as for a comment, and what it means in words (rally #500).
;;       #:border is a cell-border: for each edge a cell-line, or none (rally #484). A line's width, when it is #f, is
;;       the theme's border-width; its colour, when it is #f, is the theme's text. Two neighbours that name their
;;       shared edge: the wider line shows, of two as wide a 'double one, and else the one above or to the left.
;;       A 'double line is two with as much between them, and its width is that of all three (rally #623).
;;   (cell-drawing draw #:text? #t)   (draw g w h look) draws over the cell's ground and under its text, in its own coordinates and
;;       clipped to the cell, as a canvas's does (rally #639). look's 'foreground is the ink that the text has there. With #:text? #f the
;;       text is not drawn; it is still the cell's for copying, editing and assistive technology. It is apart from the style,
;;       which stays data that can be sent and compared.
;;   A merged range is one cell (rally #105): its top left one, whose text, kind and style it has. What the source says of
;;   the others it covers is not shown.
;;   (grid-source-merged-at s row col)          the merged range that a cell is in, or #f
;;   (grid-source-edit-cells s edit)            the cells, (row . col), that an edit puts its text in: those of its range but the
;;                                              ones a merged range covers, where a value would be hidden
;;   (grid-source-whole-range s range)          range, grown until it cuts no merged range: what a selection of it covers
;;   (items-grid-source items #:columns n #:cell (item col -> string) ...)
;;                                              a source whose rows are items (a mutable-items, an items-filter,
;;                                              an items-sort ...), with their revision; the other procedures
;;                                              take the row's item where grid-source's take its index
;;   (vector-grid-source rows #:header-rows 0)  a source over a vector (or list) of vectors (or lists)
;;                                              of strings, for tests, examples and small tables
;;
;;   (grid-range top left bottom right)        inclusive, top <= bottom and left <= right
;;   (grid-selection row column end-row end-column)
;;       the active cell (row, column), which typing edits and Shift-arrows keep, and the corner the
;;       Shift-arrows move (end-row, end-column): Excel's and Numbers' model. The range is the
;;       rectangle the two span.
;;   (cell-selection row column)               one cell, active
;;   (grid-selection-range sel)  (grid-selection-contains? sel row col)  (grid-range-contains? r row col)
;;   (grid-range-cells r)  (grid-range-count r)
;;   (cell-edit range text)                    what an edit asks: put text in every cell of range
;;
;; Selections and edits are immutable data, so a view reports them and an application matches on them.
(require "../base/contract.rkt" racket/function "../drawing/color.rkt" "items.rkt" "../drawing/text-style.rkt" (only-in "../drawing/gfx.rkt" gfx?) (only-in "../tree/signal.rkt" signal?))

(define kind/c (or/c 'plain 'header 'row-header 'section))
(define align/c (or/c 'start 'center 'end))
(define index/c exact-nonnegative-integer?)

(provide
 ;; Checked where they are made, by the structs' guards: a grid reads their fields for every cell it paints, and a
 ;; contract on each read cost two thirds of a frame (rally #110).
 (struct-out grid-range) (struct-out grid-selection) (struct-out cell-edit)
 (contract-out
  [grid-source (->* (#:rows (-> index/c) #:columns (-> index/c) #:cell (-> index/c index/c string?))
                    (#:cell-edit-text (or/c #f (-> index/c index/c string?))
                     #:column-label (-> index/c string?) #:row-label (-> index/c string?)
                     #:cell-kind (-> index/c index/c kind/c) #:align (-> index/c index/c align/c)
                     #:editable? (-> index/c index/c any/c) #:presents (-> index/c index/c any/c)
                     #:cell-style (or/c #f (-> index/c index/c (or/c #f cell-style?)))
                     #:cell-drawing (or/c #f (-> index/c index/c (or/c #f cell-drawing?)))
                     #:merges (or/c #f (-> grid-range? (listof grid-range?)))
                     #:loading? (or/c #f (-> index/c index/c any/c))
                     #:revision (or/c #f signal?))
                    grid-source?)]
  [items-grid-source (->* (items? #:columns (or/c index/c (-> index/c)) #:cell (-> any/c index/c string?))
                          (#:cell-edit-text (or/c #f (-> any/c index/c string?))
                           #:column-label (-> index/c string?) #:row-label (-> index/c string?)
                           #:cell-kind (-> any/c index/c kind/c) #:align (-> any/c index/c align/c)
                           #:editable? (-> any/c index/c any/c) #:presents (-> any/c index/c any/c)
                           #:cell-style (or/c #f (-> any/c index/c (or/c #f cell-style?)))
                           #:cell-drawing (or/c #f (-> any/c index/c (or/c #f cell-drawing?)))
                           #:merges (or/c #f (-> grid-range? (listof grid-range?))))
                          grid-source?)]
  [grid-source-revision (-> grid-source? (or/c #f signal?))]
  [vector-grid-source (->* ((or/c vector? list?)) (#:header-rows index/c) grid-source?)]
  [grid-source? (-> any/c boolean?)]
  [grid-source-rows (-> grid-source? index/c)]
  [grid-source-columns (-> grid-source? index/c)]
  [grid-source-cell (-> grid-source? index/c index/c string?)]
  [grid-source-cell-edit-text (-> grid-source? index/c index/c string?)]
  [grid-source-column-label (-> grid-source? index/c string?)]
  [grid-source-row-label (-> grid-source? index/c string?)]
  [grid-source-cell-kind (-> grid-source? index/c index/c kind/c)]
  [grid-source-align (-> grid-source? index/c index/c align/c)]
  [grid-source-editable? (-> grid-source? index/c index/c boolean?)]
  [grid-source-presents (-> grid-source? index/c index/c any/c)]
  [grid-source-cell-style (-> grid-source? index/c index/c (or/c #f cell-style?))]
  [grid-source-cell-drawing (-> grid-source? index/c index/c (or/c #f cell-drawing?))]
  [grid-source-loading? (-> grid-source? index/c index/c boolean?)]
  [grid-source-merges? (-> grid-source? boolean?)]
  [grid-source-merges (-> grid-source? grid-range? (listof grid-range?))]
  [grid-source-merged-at (-> grid-source? index/c index/c (or/c #f grid-range?))]
  [grid-source-edit-cells (-> grid-source? cell-edit? (listof (cons/c index/c index/c)))]
  [grid-source-whole-range (-> grid-source? grid-range? grid-range?)]
  [rename make-cell-style cell-style
          (->* () (#:text text-style? #:fill (or/c #f symbol? color/c) #:wrap? boolean? #:vertical-align (or/c 'top 'center 'bottom)
                   #:overflow? boolean? #:border (or/c #f cell-border?)
                   #:indent (and/c rational? (>=/c 0)) #:whole? boolean? #:mark (or/c #f cell-mark?))
               cell-style?)]
  [cell-style? (-> any/c boolean?)]
  [cell-style-text (-> cell-style? text-style?)]
  [cell-style-fill (-> cell-style? (or/c #f symbol? color/c))]
  [cell-style-wrap? (-> cell-style? boolean?)]
  [cell-style-vertical-align (-> cell-style? (or/c 'top 'center 'bottom))]
  [cell-style-overflow? (-> cell-style? boolean?)]
  [cell-style-border (-> cell-style? (or/c #f cell-border?))]
  [cell-style-indent (-> cell-style? (and/c rational? (>=/c 0)))]
  [cell-style-whole? (-> cell-style? boolean?)]
  [cell-style-mark (-> cell-style? (or/c #f cell-mark?))]
  [rename make-cell-drawing cell-drawing (->* ((-> gfx? real? real? hash? any)) (#:text? boolean?) cell-drawing?)]
  [cell-drawing? (-> any/c boolean?)]
  [cell-drawing-draw (-> cell-drawing? (-> gfx? real? real? hash? any))]
  [cell-drawing-text? (-> cell-drawing? boolean?)]
  [rename make-cell-mark cell-mark (->* (string?) (#:color (or/c #f symbol? color/c)) cell-mark?)]
  [cell-mark? (-> any/c boolean?)]
  [cell-mark-text (-> cell-mark? string?)]
  [cell-mark-color (-> cell-mark? (or/c #f symbol? color/c))]
  [rename make-cell-line cell-line
          (->* () (#:width (or/c #f (and/c real? positive?)) #:color (or/c #f symbol? color/c)
                   #:kind (or/c 'solid 'double 'dashed 'dotted))
               cell-line?)]
  [cell-line? (-> any/c boolean?)]
  [cell-line-width (-> cell-line? (or/c #f (and/c real? positive?)))]
  [cell-line-color (-> cell-line? (or/c #f symbol? color/c))]
  [cell-line-kind (-> cell-line? (or/c 'solid 'double 'dashed 'dotted))]
  [rename make-cell-border cell-border
          (->* () (#:top (or/c #f cell-line?) #:right (or/c #f cell-line?) #:bottom (or/c #f cell-line?) #:left (or/c #f cell-line?))
               cell-border?)]
  [cell-border? (-> any/c boolean?)]
  [cell-border-top (-> cell-border? (or/c #f cell-line?))]
  [cell-border-right (-> cell-border? (or/c #f cell-line?))]
  [cell-border-bottom (-> cell-border? (or/c #f cell-line?))]
  [cell-border-left (-> cell-border? (or/c #f cell-line?))]
  [column-letters (-> index/c string?)]
  [cell-selection (-> index/c index/c grid-selection?)]
  [grid-selection-range (-> grid-selection? grid-range?)]
  [grid-selection-contains? (-> grid-selection? index/c index/c boolean?)]
  [grid-selection-single? (-> grid-selection? boolean?)]
  [grid-range-contains? (-> grid-range? index/c index/c boolean?)]
  [grid-range-count (-> grid-range? exact-positive-integer?)]
  [grid-range-cells (-> grid-range? (listof (cons/c index/c index/c)))]
  [grid-selection-clamp (-> grid-selection? index/c index/c (or/c #f grid-selection?))])
 grid-source-styles?)

;; ---- sources --------------------------------------------------------------------------------------

(struct grid-source (rows* columns* cell* column-label* row-label* kind* align* editable* presents* revision style* merges* loading* edit-text* drawing*)
  #:name grid-source-struct #:constructor-name grid-source*)

;; A, B, ... Z, AA, AB, ... as a spreadsheet names its columns.
(define (column-letters i)
  (let loop ([n i] [acc '()])
    (define acc* (cons (integer->char (+ 65 (remainder n 26))) acc))
    (if (< n 26) (list->string acc*) (loop (sub1 (quotient n 26)) acc*))))

(define (grid-source #:rows rows #:columns columns #:cell cell #:cell-edit-text [edit-text #f]
                     #:column-label [column-label column-letters]
                     #:row-label [row-label (lambda (r) (number->string (add1 r)))]
                     #:cell-kind [kind (const 'plain)] #:align [align (const 'start)]
                     #:editable? [editable? (const #t)] #:presents [presents (const #f)]
                     #:cell-style [style #f] #:cell-drawing [drawing #f] #:merges [merges #f] #:loading? [loading? #f] #:revision [revision #f])
  (grid-source* rows columns cell column-label row-label kind align editable? presents revision style merges loading? edit-text drawing))

;; Rows that are items: what a list reads (items.rkt), under a grid. The selection stays at its indexes when the
;; items are sorted or filtered, as in any grid.
(define (items-grid-source xs #:columns columns #:cell cell #:cell-edit-text [edit-text #f]
                           #:column-label [column-label column-letters]
                           #:row-label [row-label (lambda (r) (number->string (add1 r)))]
                           #:cell-kind [kind (const 'plain)] #:align [align (const 'start)]
                           #:editable? [editable? (const #t)] #:presents [presents (const #f)]
                           #:cell-style [style #f] #:cell-drawing [drawing #f] #:merges [merges #f])
  (define ((of-item f) r c) (f (items-ref xs r) c))
  (grid-source #:rows (lambda () (items-count xs)) #:columns (if (procedure? columns) columns (lambda () columns))
               #:cell (of-item cell) #:cell-edit-text (and edit-text (of-item edit-text)) #:column-label column-label #:row-label row-label
               #:cell-kind (of-item kind) #:align (of-item align) #:editable? (of-item editable?)
               #:presents (of-item presents) #:cell-style (and style (of-item style)) #:cell-drawing (and drawing (of-item drawing))
               #:merges merges #:revision (items-revision xs)))

(define (grid-source-rows s) ((grid-source-rows* s)))
(define (grid-source-columns s) ((grid-source-columns* s)))
(define (grid-source-cell s r c) ((grid-source-cell* s) r c))
(define (grid-source-cell-edit-text s r c) ((or (grid-source-edit-text* s) (grid-source-cell* s)) r c))
(define (grid-source-column-label s c) ((grid-source-column-label* s) c))
(define (grid-source-row-label s r) ((grid-source-row-label* s) r))
(define (grid-source-cell-kind s r c) ((grid-source-kind* s) r c))
(define (grid-source-align s r c) ((grid-source-align* s) r c))
(define (grid-source-editable? s r c) (and ((grid-source-editable* s) r c) #t))
(define (grid-source-presents s r c) ((grid-source-presents* s) r c))
;; None costs a source that does not have it more than the question whether it has.
(define (grid-source-cell-style s r c) (let ([f (grid-source-style* s)]) (and f (f r c))))
(define (grid-source-cell-drawing s r c) (let ([f (grid-source-drawing* s)]) (and f (f r c))))
;; For the painter: a source with no styles has no overflow and no cell borders, so it need not be asked for either.
(define (grid-source-styles? s) (and (grid-source-style* s) #t))
(define (grid-source-loading? s r c) (let ([f (grid-source-loading* s)]) (and f (f r c) #t)))
(define (grid-source-merges? s) (and (grid-source-merges* s) #t))
(define (grid-source-merges s range) (let ([f (grid-source-merges* s)]) (if f (f range) '())))
(define (grid-source-merged-at s r c)
  (and (grid-source-merges? s)
       (for/first ([m (in-list (grid-source-merges s (grid-range r c r c)))] #:when (grid-range-contains? m r c)) m)))
(define (grid-source-whole-range s range)
  (let grow ([range range])
    (define grown
      (for/fold ([g range]) ([m (in-list (grid-source-merges s range))] #:when (touch? m range))
        (grid-range (min (grid-range-top g) (grid-range-top m)) (min (grid-range-left g) (grid-range-left m))
                    (max (grid-range-bottom g) (grid-range-bottom m)) (max (grid-range-right g) (grid-range-right m)))))
    (if (equal? grown range) range (grow grown))))
;; A cell-edit is one range and one text, for one step of an application's undo, so the cells to pass over are told apart here.
(define (grid-source-edit-cells s e)
  (define range (cell-edit-range e))
  (define merges (grid-source-merges s range))
  (define (covered? r c)
    (for/or ([m (in-list merges)])
      (and (grid-range-contains? m r c) (not (and (= r (grid-range-top m)) (= c (grid-range-left m)))))))
  (if (null? merges)
      (grid-range-cells range)
      (filter (lambda (rc) (not (covered? (car rc) (cdr rc)))) (grid-range-cells range))))
(define (touch? a b)
  (and (<= (grid-range-top a) (grid-range-bottom b)) (<= (grid-range-top b) (grid-range-bottom a))
       (<= (grid-range-left a) (grid-range-right b)) (<= (grid-range-left b) (grid-range-right a))))

(define line-kind/c (or/c 'solid 'double 'dashed 'dotted))
(define line-width/c (or/c #f (and/c real? positive?)))
(define line-color/c (or/c #f symbol? color/c))
(struct cell-line (width color kind) #:transparent
  #:guard (lambda (width color kind name)
            (unless (line-width/c width) (raise-argument-error name "(or/c #f (and/c real? positive?))" width))
            (unless (line-color/c color) (raise-argument-error name "(or/c #f symbol? color/c)" color))
            (unless (line-kind/c kind) (raise-argument-error name "(or/c 'solid 'double 'dashed 'dotted)" kind))
            (values width color kind)))
(define (make-cell-line #:width [width #f] #:color [color #f] #:kind [kind 'solid])
  (cell-line width color kind))
(struct cell-border (top right bottom left) #:transparent
  #:guard (lambda (top right bottom left name)
            (for ([edge (in-list (list top right bottom left))] [what (in-list '("top" "right" "bottom" "left"))])
              (unless (or (not edge) (cell-line? edge))
                (raise-argument-error name (format "(or/c #f cell-line?) for ~a" what) edge)))
            (values top right bottom left)))
(define (make-cell-border #:top [top #f] #:right [right #f] #:bottom [bottom #f] #:left [left #f])
  (cell-border top right bottom left))

(struct cell-drawing (draw text?))
(define (make-cell-drawing draw #:text? [text? #t]) (cell-drawing draw text?))
(struct cell-mark (text color) #:transparent)
(define (make-cell-mark text #:color [color #f]) (cell-mark text color))

(struct cell-style (text fill wrap? vertical-align overflow? border indent whole? mark) #:transparent)
(define (make-cell-style #:text [text plain-text-style] #:fill [fill #f] #:wrap? [wrap? #f] #:vertical-align [vertical-align 'center]
                         #:overflow? [overflow? #f] #:border [border #f] #:indent [indent 0] #:whole? [whole? #f] #:mark [mark #f])
  (unless (or (not border) (cell-border? border))
    (raise-argument-error 'cell-style "(or/c #f cell-border?)" border))
  (cell-style text fill wrap? vertical-align overflow? border indent whole? mark))

;; Rows of strings; a short row reads as empty cells, so ragged tables need no padding.
(define (vector-grid-source rows #:header-rows [header-rows 0])
  (define rv (for/vector ([r rows]) (if (vector? r) r (list->vector r))))
  (define ncols (for/fold ([m 0]) ([r (in-vector rv)]) (max m (vector-length r))))
  (grid-source #:rows (lambda () (vector-length rv)) #:columns (lambda () ncols)
               #:cell (lambda (r c) (let ([row (vector-ref rv r)]) (if (< c (vector-length row)) (vector-ref row c) "")))
               #:cell-kind (lambda (r c) (if (< r header-rows) 'header 'plain))))

;; ---- selections -----------------------------------------------------------------------------------

(define (check-indexes! name . labelled)
  (let loop ([l labelled])
    (unless (null? l)
      (unless (exact-nonnegative-integer? (cadr l))
        (raise-argument-error name (format "exact-nonnegative-integer? for ~a" (car l)) (cadr l)))
      (loop (cddr l)))))
;; A range's top and left are not past its bottom and right; a selection's corner may be on either side of its
;; active cell.
(struct grid-range (top left bottom right) #:transparent
  #:guard (lambda (top left bottom right name)
            (check-indexes! name "top" top "left" left "bottom" bottom "right" right)
            (unless (and (<= top bottom) (<= left right))
              (raise-arguments-error name "a range's top and left are not past its bottom and right"
                                     "top" top "left" left "bottom" bottom "right" right))
            (values top left bottom right)))
(struct grid-selection (row column end-row end-column) #:transparent
  #:guard (lambda (row column end-row end-column name)
            (check-indexes! name "row" row "column" column "end-row" end-row "end-column" end-column)
            (values row column end-row end-column)))
(struct cell-edit (range text) #:transparent
  #:guard (lambda (range text name)
            (unless (grid-range? range) (raise-argument-error name "grid-range?" range))
            (unless (string? text) (raise-argument-error name "string?" text))
            (values range text)))

(define (cell-selection r c) (grid-selection r c r c))
(define (grid-selection-range s)
  (match-selection s (lambda (r c er ec) (grid-range (min r er) (min c ec) (max r er) (max c ec)))))
(define (match-selection s f)
  (f (grid-selection-row s) (grid-selection-column s) (grid-selection-end-row s) (grid-selection-end-column s)))
(define (grid-range-contains? g r c)
  (and (<= (grid-range-top g) r (grid-range-bottom g)) (<= (grid-range-left g) c (grid-range-right g))))
(define (grid-selection-contains? s r c) (grid-range-contains? (grid-selection-range s) r c))
(define (grid-selection-single? s)
  (and (= (grid-selection-row s) (grid-selection-end-row s)) (= (grid-selection-column s) (grid-selection-end-column s))))
(define (grid-range-count g)
  (* (add1 (- (grid-range-bottom g) (grid-range-top g))) (add1 (- (grid-range-right g) (grid-range-left g)))))
(define (grid-range-cells g)
  (for*/list ([r (in-range (grid-range-top g) (add1 (grid-range-bottom g)))]
              [c (in-range (grid-range-left g) (add1 (grid-range-right g)))])
    (cons r c)))

;; The selection inside a table of nrows by ncols, or #f when the table has no cells: a table that
;; shrank under a selection keeps the part that still exists.
(define (grid-selection-clamp s nrows ncols)
  (and (positive? nrows) (positive? ncols)
       (match-selection s (lambda (r c er ec)
                            (define (rr x) (min x (sub1 nrows))) (define (cc x) (min x (sub1 ncols)))
                            (grid-selection (rr r) (cc c) (rr er) (cc ec))))))

(module+ test
  (require rackunit)
  (check-equal? (map column-letters '(0 1 25 26 27 51 52 701 702)) '("A" "B" "Z" "AA" "AB" "AZ" "BA" "ZZ" "AAA"))
  (define s (grid-selection 3 4 1 6))
  (check-equal? (grid-selection-range s) (grid-range 1 4 3 6))
  (check-true (grid-selection-contains? s 2 5))
  (check-false (grid-selection-contains? s 0 5))
  (check-equal? (grid-range-count (grid-selection-range s)) 9)
  (check-equal? (grid-range-cells (grid-range 0 0 1 1)) '((0 . 0) (0 . 1) (1 . 0) (1 . 1)))
  (check-equal? (grid-selection-clamp s 2 5) (grid-selection 1 4 1 4))
  (check-false (grid-selection-clamp s 0 5))
  (define merged (list (grid-range 1 1 2 2) (grid-range 2 3 4 3)))
  (define m (grid-source #:rows (lambda () 9) #:columns (lambda () 9) #:cell (lambda (r c) "") #:merges (lambda (range) merged)))
  (check-equal? (grid-source-merged-at m 2 1) (grid-range 1 1 2 2))
  (check-false (grid-source-merged-at m 0 0))
  (check-equal? (grid-source-whole-range m (grid-range 0 0 1 1)) (grid-range 0 0 2 2))
  (check-equal? (grid-source-whole-range m (grid-range 2 2 2 3)) (grid-range 1 1 4 3) "and what the grown range cuts in turn")
  (check-equal? (grid-source-whole-range m (grid-range 5 5 6 6)) (grid-range 5 5 6 6))
  (check-equal? (grid-source-edit-cells m (cell-edit (grid-range 0 1 2 2) "x")) '((0 . 1) (0 . 2) (1 . 1)) "no value is hidden")
  (check-equal? (grid-source-edit-cells m (cell-edit (grid-range 2 2 2 2) "x")) '() "a covered cell takes none")
  (define v (vector-grid-source '(("a" "b") ("c")) #:header-rows 1))
  (check-equal? (list (grid-source-rows v) (grid-source-columns v)) '(2 2))
  (check-equal? (grid-source-cell v 1 1) "" "a short row reads as empty cells")
  (check-equal? (grid-source-cell-kind v 0 0) 'header)
  (check-equal? (grid-source-row-label v 0) "1"))
