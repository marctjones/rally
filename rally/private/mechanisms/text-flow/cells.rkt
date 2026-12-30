#lang racket/base
;; The cells of a table laid out, and lines in rows: every line of letters is at a place in a row, whether the row is the line itself or a
;; table's, with a line of each cell.
(require racket/list (only-in racket/math exact-round) "../../base/rich-text.rkt"
         (only-in "../../base/text-lib.rkt" text-table-row-height text-table-cell-margins text-table-cell-place) "../../base/geom.rkt" "../../drawing/text-layout.rkt" "flow.rkt" "tables.rkt" "rows.rkt")
(provide flow-row-height (struct-out cell-layout) cell-stop lay-cell row-height (struct-out flow-place) flow-place-cell cells-in
         flow-row-places flow-place-at flow-place-in flow-place-beside flow-x-at rows-on flow-table-at flow-row-table flow-row-right
         (struct-out flow-cell) flow-row-cells)

(define (flow-row-height r) (if (text-row? r) (text-row-full-height r) (row-height (table-row-layout r) (flow-row-index r))))

;; A table is a block with a row for each of its own. A cell's text is a flow by itself, over the same text and with the same
;; cache, as wide as the cell, so a key in a cell lays out a piece of that cell and nothing beside it.
;;
;; - Only the rows asked for are laid out. A row is as high as its highest cell. What a cell merged over several rows needs
;;   beyond the others goes to its last row, so a row's height depends on rows above it, as far up as merged cells reach. A row
;;   may say how high it is at least, or exactly: then a cell may be higher, and what is over is not drawn.
;; - Where a cell is higher than its text, that is at the top, in the middle or at the bottom. That moves its lines and never makes a row higher.
;; - A row shows its part of a cell that is merged over several, so what is drawn is always one row, wherever the next one
;;   is. The lines keep a place each: a row can be cut between two.
;; - The table's widths are kept, but all are made narrower alike when they do not fit; columns that say none share what is
;;   left. With no width to fit, those are `loose-column` wide.
;; - Columns go the way that the first letter in the table is read, and a table read from the right stands at the right, as Word has it. Only
;;   where cells are is changed by that (mirror): what is asked by row and column is the same.

;; lines: (cons line y), y from the first one's top. height: theirs together.
(struct cell-layout (cell flow lines height))

(define (cell-edges l cell)
  (define-values (edges c) (values (table-layout-edges l) (text-table-cell-column cell)))
  (define-values (from to) (values (vector-ref edges c) (vector-ref edges (+ c (text-table-cell-column-span cell)))))
  (define m (table-layout-mirror l))
  (if m (values (- m to) (- m from)) (values from to)))
(define (cell-left l cell) (let-values ([(left _right) (cell-edges l cell)]) left))
(define (cell-right l cell) (let-values ([(_left right) (cell-edges l cell)]) right))
(define (margin l cell side)
  (define own (hash-ref (text-table-cell-properties cell) 'cell-margins #f))
  ((case side [(top) first] [(end) second] [(bottom) third] [else fourth])
   (if own (let ([said (text-table-cell-margins (table-layout-table l) cell)]) (if said (scaled-margins said (zoom-of l)) (table-layout-margins l))) (table-layout-margins l))))
(define (zoom-of l) (text-flow-zoom (table-layout-flow l)))
;; the room for the line at a cell's left edge, and the margins at the left and the right of its text
(define (cell-line-room l cell)
  (define c (text-table-cell-column cell))
  (line-room l (if (table-layout-mirror l) (+ c (text-table-cell-column-span cell)) c) (text-table-column-count (table-layout-table l))))
(define (left-margin l cell) (margin l cell (if (table-layout-mirror l) 'end 'start)))
(define (right-margin l cell) (margin l cell (if (table-layout-mirror l) 'start 'end)))
;; what is above a cell's text and below it at least
(define (room-above l cell) (+ (line-room l (text-table-cell-row cell) (vector-length (table-rows l))) (margin l cell 'top)))
(define (room-below l cell) (+ (margin l cell 'bottom) (if (= (cell-stop cell) (vector-length (table-rows l))) (table-layout-outside l) 0)))
;; the first line's top, from its cell's
(define (first-y l cell)
  (define top (room-above l cell))
  (define part (case (text-table-cell-place cell) [(center) 1/2] [(bottom) 1] [else #f]))
  (cond [part
         (define free (- (rows-above l cell (cell-stop cell)) top (cell-layout-height (lay-cell l cell)) (room-below l cell)))
         (+ top (exact-round (* part (max 0 free))))]
        [else top]))
(define (cell-stop cell) (+ (text-table-cell-row cell) (text-table-cell-row-span cell)))
(define (lay-cell l cell)
  (define f (table-layout-flow l))
  (define range (cons (text-table-cell-from cell) (text-table-cell-to cell)))
  (hash-ref! (table-layout-cells l)
             (+ (* (text-table-cell-row cell) (text-table-column-count (table-layout-table l))) (text-table-cell-column cell))
             (lambda ()
               (define own
                 (struct-copy text-flow f [carry #f] [width (max 20 (- (cell-right l cell) (cell-left l cell) (cell-line-room l cell) (left-margin l cell) (right-margin l cell)))]
                              [pieces (make-hasheqv)] [starts (make-hasheqv)] [line (box #f)] [range range] [floats #f] [unlettered (if (table-layout-mirror l) 'rtl 'ltr)]))
               (let loop ([r (flow-top-row own (car range))] [y 0] [lines '()])
                 (if r
                     (loop (flow-row-after own r) (+ y (flow-row-height r)) (cons (cons r y) lines))
                     (cell-layout cell own (reverse lines) y))))))

(define (row-height l i)
  (define r (vector-ref (table-rows l) i))
  (define t (table-layout-table l))
  (define rows (vector-length (table-rows l)))
  (define-values (above below) (values (line-room l i rows) (if (= (add1 i) rows) (table-layout-outside l) 0)))
  ;; from the line above it to the one below it
  (define said (text-table-row-height t i))
  (define asked (and said (+ (max 1 (exact-round (* (zoom-of l) (if (pair? said) (second said) said)))) below)))
  (define (as-high-as-cells)
    (for/fold ([h (if (for/or ([c (in-range (text-table-column-count t))]) (= (cell-stop (text-table-cell-ref t i c)) (add1 i)))
                      0     ; as high as its cells, each of which has a line
                      (let ([margins (table-layout-margins l)])
                        (+ above (first margins) (third margins) below (ceiling (layout-line-height (text-flow-base (table-layout-flow l)))))))])
              ([c (in-range (text-table-column-count t))])
      (define cell (text-table-cell-ref t i c))
      (if (= (cell-stop cell) (add1 i))
          (max h (- (+ (room-above l cell) (cell-layout-height (lay-cell l cell)) (room-below l cell)) (rows-above l cell i)))
          h)))
  (or (table-row-known-height r)
      (let ([h (cond [(pair? said) asked] [asked (max asked (as-high-as-cells))] [else (as-high-as-cells)])])
        (set-table-row-known-height! r h)
        h)))
;; How far above row i a cell starts that is seen in it.
(define (rows-above l cell i) (for/sum ([j (in-range (text-table-cell-row cell) i)]) (row-height l j)))

;; ---- places -----------------------------------------------------------------------------------------

;; line: a line of letters. row: the row it is in, and x and y: where its left end and its top are from that row's. For a line
;; of a merged cell y may be above the row's top. inside: the cell-layout it is of, or #f.
(struct flow-place (row line x y inside))
(define (flow-place-cell p) (and (flow-place-inside p) (cell-layout-cell (flow-place-inside p))))
(define (cell-line-x l cell) (+ (cell-left l cell) (cell-line-room l cell) (left-margin l cell)))

;; A line of a cell, in the row where its top is.
(define (place-line l inside line)
  (define cell (cell-layout-cell inside))
  (define y0 (+ (first-y l cell) (cdr (assq line (cell-layout-lines inside)))))
  (let loop ([i (text-table-cell-row cell)] [y y0])
    (define h (row-height l i))
    (if (and (>= y h) (< (add1 i) (cell-stop cell)))
        (loop (add1 i) (- y h))
        (flow-place (vector-ref (table-rows l) i) line (cell-line-x l cell) y inside))))
(define (place-row r) (flow-place r r 0 0 #f))

(define (cells-in r)
  (define t (table-layout-table (table-row-layout r)))
  (for*/list ([c (in-range (text-table-column-count t))]
              [cell (in-value (text-table-cell-ref t (flow-row-index r) c))] #:when (= c (text-table-cell-column cell)))
    cell))
(define (flow-row-places f r)
  (cond
    [(text-row? r) (list (place-row r))]
    [else
     (define l (table-row-layout r))
     (define h (flow-row-height r))
     (for*/list ([cell (in-list (cells-in r))]
                 [inside (in-value (lay-cell l cell))]
                 [above (in-value (rows-above l cell (flow-row-index r)))]
                 [line+y (in-list (cell-layout-lines inside))]
                 [y (in-value (- (+ (first-y l cell) (cdr line+y)) above))]
                 #:when (and (< y h) (> (+ y (flow-row-height (car line+y))) 0)))
       (flow-place r (car line+y) (cell-line-x l cell) y inside))]))

;; The cell whose text shows a position of a table's row, and the place in it: what is typed on a line that ends a row would
;; be a cell more, so such a position is taken to the end of the cell before it.
(define (cell-for t r pos affinity)
  (define cell (text-table-cell-at t pos))
  (if cell
      (values cell (max (text-table-cell-from cell) (min pos (text-table-cell-to cell))) affinity)
      (let ([last (text-table-cell-ref t (flow-row-index r) (sub1 (text-table-column-count t)))])
        (values last (text-table-cell-to last) 'before))))
(define (flow-place-at f pos [affinity 'after])
  (define r (flow-row-at f pos affinity))
  (cond
    [(text-row? r) (place-row r)]
    [else
     (define l (table-row-layout r))
     (define-values (cell at side) (cell-for (table-layout-table l) r pos affinity))
     (define inside (lay-cell l cell))
     (place-line l inside (flow-row-at (cell-layout-flow inside) at side))]))

(define (column-at l x0)
  (define edges (table-layout-edges l))
  (define x (if (table-layout-mirror l) (- (table-layout-mirror l) x0) x0))
  (or (for/last ([c (in-range (sub1 (vector-length edges)))] #:when (<= (vector-ref edges c) x)) c) 0))
(define (cell-under r x)
  (define l (table-row-layout r))
  (text-table-cell-ref (table-layout-table l) (flow-row-index r) (column-at l x)))
;; The line nearest a point of row r: in a table, of the cell there.
(define (flow-place-in f r x y)
  (cond
    [(text-row? r) (place-row r)]
    [else
     (define l (table-row-layout r))
     (define cell (cell-under r x))
     (define inside (lay-cell l cell))
     (define top (- (first-y l cell) (rows-above l cell (flow-row-index r))))
     (define lines (cell-layout-lines inside))
     (define line+y (or (for/last ([q (in-list lines)] #:when (<= (+ top (cdr q)) y)) q) (car lines)))
     (flow-place r (car line+y) (cell-line-x l cell) (+ top (cdr line+y)) inside)]))
;; The line above or below a place: the next of its cell, then of the cell above or below that one at x, then the row
;; before or after the table; #f at the text's start and end.
(define (flow-place-beside f p x dir)
  (define down? (eq? dir 'down))
  (define next (if down? flow-row-after flow-row-before))
  (define (enter r)
    (cond
      [(not r) #f]
      [(text-row? r) (place-row r)]
      [else
       (define l (table-row-layout r))
       (define inside (lay-cell l (cell-under r x)))
       (place-line l inside (car ((if down? first last) (cell-layout-lines inside))))]))
  (define inside (flow-place-inside p))
  (cond
    [(not inside) (enter (next f (flow-place-row p)))]
    [(next (cell-layout-flow inside) (flow-place-line p)) => (lambda (line) (place-line (table-row-layout (flow-place-row p)) inside line))]
    [else
     (define rows (table-rows (table-row-layout (flow-place-row p))))
     (define cell (cell-layout-cell inside))
     (define i (if down? (cell-stop cell) (sub1 (text-table-cell-row cell))))
     (enter (if (< -1 i (vector-length rows))
                (vector-ref rows i)
                (next f (vector-ref rows (if down? (sub1 (vector-length rows)) 0)))))]))

(define (flow-x-at f pos [affinity 'after]) (let ([p (flow-place-at f pos affinity)]) (+ (flow-place-x p) (flow-caret-x f (flow-place-line p) pos affinity))))
;; n lines down from the one that shows pos (up below 0), or as many as there are: how many, and the place nearest x in the last of them.
(define (rows-on f pos affinity x n)
  (define-values (p gone)
    (for/fold ([p (flow-place-at f pos affinity)] [gone 0]) ([_ (in-range (abs n))])
      (define q (flow-place-beside f p x (if (> n 0) 'down 'up)))
      #:break (not q)
      (values q (add1 gone))))
  (cond [(= gone 0) (values 0 pos affinity)]
        [else (define-values (q side) (flow-hit f (flow-place-line p) (- x (flow-place-x p)))) (values gone q side)]))

(define (flow-table-at f pos) (let ([l (table-over f pos)]) (and l (table-layout-table l))))
(define (flow-row-table r) (and (table-row? r) (table-layout-table (table-row-layout r))))
;; How far right a row reaches.
(define (flow-row-right r)
  (if (text-row? r)
      (flow-row-width r)
      (let* ([l (table-row-layout r)] [edges (table-layout-edges l)]) (+ (table-layout-outside l) (let ([m (table-layout-mirror l)]) (if m (- m (vector-ref edges 0)) (vector-ref edges (sub1 (vector-length edges)))))))))
;; bounds: its part of the row, from the row's left end and top
(struct flow-cell (cell bounds) #:transparent)
(define (flow-row-cells r)
  (if (text-row? r)
      '()
      (let ([l (table-row-layout r)])
        (for/list ([cell (in-list (cells-in r))])
          (flow-cell cell (rect (cell-left l cell) 0 (- (cell-right l cell) (cell-left l cell)) (flow-row-height r)))))))
