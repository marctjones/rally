#lang racket/base
;; Rows of a text at places on a surface (layer 2; docs/DESIGN.md section 11, C2, "Placed text"; rally #468). A flow (text-flow.rkt) says
;; what its rows are; a placement says which of them stand where, and answers what is asked of places: which line is at a point, where a
;; position is. The text view's is made by its scroll, one row below another. Nothing here takes that for given: the next row may be anywhere,
;; a row may show in part, and it may stand in two places, as a page's rows and a table's headings on each page do.
;;
;;   (placement flow rows)              rows: placed rows, from the top down
;;   (placed-row row x y top bottom)    a flow's row with its top left corner at x, y. It shows between top and bottom, no more
;;   (cut-row row x y top bottom over under after? before?)   a table's row on a page. When the page starts or ends in it, only the lines are there whose bottom is below over and not
;;                                      below under, both from the row's top. The lines of two cells do not end at one height, so where a row is cut the
;;                                      clip alone would leave parts of some. after?, before?: the page starts with it, or ends with it, and the table has more
;;                                      on the other side, so a line closes it there
;;   (repeated-row row x y top bottom)   a row of a table's head once more, on a page that the table goes on to. The text has it on a page before, so
;;                                      it is painted, and no caret, selection or press goes into it
;;   (placed-row-moved r x y from to)   the same row x further right and y further down, showing no more than from..to there
;;   (placed-row-lines f row)           the lines of a placed row
;;   (placed-line place row)            a line of one: a place (text-flow.rkt), and the placed row that it is in
;;
;;   (scroll-placement f top offset x y from to)   the rows that show between from and to when the row that has position top starts offset
;;                                      above y, and each other one where the one before it ends. Rows above that one only for a from
;;                                      above 0: a view with room above its first row leaves it empty
;;   (placement-lines p)                every line of every row, from the top down; a line of a merged cell once, which more rows have
;;   (placement-text-lines p)           each line of the text once, in its order: where it shows, when it stands in several places
;;   (placement-row-at p y)             the row at y, or the nearest one. #f when there is none, as from those that follow
;;   (placement-line-at p x y)          the line nearest a point
;;   (placement-position-at p x y)      -> the position nearest a point and its affinity, or #f and #f
;;   (placement-line-of p place)        the line that shows a place of the flow's, where it is in sight if it is anywhere
;;   (placement-caret p pos affinity)   the caret's place there: a rectangle one wide and as high as the line, or #f when that is out of sight
;;   (placement-range-rects p from to)  a rectangle for each piece of each line in sight that shows some of from..to; for from = to, one of no
;;                                      width where a caret would be, or none
;;   (placement-ranges p)               the same as a procedure of from and to, for many ranges: the lines in sight are found once
;;   (placement-shown p)                what the lines show that is not in the text (flow-shown), with its bounds on the surface
;;
;;   A line's top is where its letters' line starts, below the space above it; it is flow-row-line-height high. A line is in sight when
;;   some of that is.
(require "../base/contract.rkt" racket/list "text-flow.rkt" "../base/geom.rkt" "../base/text-lib.rkt" "../drawing/text-layout.rkt")
(define position/c exact-nonnegative-integer?)
(provide
 (contract-out
  [struct placement ([flow text-flow?] [rows (listof placed-row?)])]
  [struct placed-row ([row flow-row?] [x real?] [y real?] [top real?] [bottom real?])]
  [struct (cut-row placed-row) ([row flow-row?] [x real?] [y real?] [top real?] [bottom real?] [over real?] [under real?] [after? boolean?] [before? boolean?])]
  [struct (repeated-row placed-row) ([row flow-row?] [x real?] [y real?] [top real?] [bottom real?])]
  [placed-row-moved (-> placed-row? real? real? real? real? placed-row?)]
  [placed-row-lines (-> text-flow? placed-row? (listof placed-line?))]
  [struct placed-line ([place flow-place?] [row placed-row?])]
  [placed-line-line (-> placed-line? flow-line?)]
  [placed-line-x (-> placed-line? real?)]
  [placed-line-y (-> placed-line? real?)]
  [placed-line-top (-> placed-line? real?)]
  [placed-line-height (-> placed-line? real?)]
  [placed-line-in-sight? (-> placed-line? boolean?)]
  [scroll-placement (-> text-flow? position/c real? real? real? real? real? placement?)]
  [placement-lines (-> placement? (listof placed-line?))]
  [placement-text-lines (-> placement? (listof placed-line?))]
  [placement-row-at (-> placement? real? (or/c #f placed-row?))]
  [placement-line-at (-> placement? real? real? (or/c #f placed-line?))]
  [placement-position-at (-> placement? real? real? (values (or/c #f position/c) (or/c #f affinity/c)))]
  [placement-line-of (-> placement? flow-place? (or/c #f placed-line?))]
  [placement-caret (-> placement? position/c affinity/c (or/c #f rect?))]
  [placement-range-rects (-> placement? position/c position/c (listof rect?))]
  [placement-ranges (-> placement? (-> position/c position/c (listof rect?)))]
  [placement-shown (-> placement? (listof flow-shown?))]))

(struct placement (flow rows))
(struct placed-row (row x y top bottom))
(struct cut-row placed-row (over under after? before?))
(struct repeated-row placed-row ())
(struct placed-line (place row))

(define (placed-row-moved r x y from to)
  (define-values (left top) (values (+ (placed-row-x r) x) (+ (placed-row-y r) y)))
  (define-values (high low) (values (max from (+ (placed-row-top r) y)) (min to (+ (placed-row-bottom r) y))))
  (cond [(cut-row? r) (cut-row (placed-row-row r) left top high low (cut-row-over r) (cut-row-under r) (cut-row-after? r) (cut-row-before? r))]
        [(repeated-row? r) (repeated-row (placed-row-row r) left top high low)]
        [else (placed-row (placed-row-row r) left top high low)]))

(define (row-height r) (flow-row-height (placed-row-row r)))
(define (row-bottom r) (+ (placed-row-y r) (row-height r)))
(define (placed-line-line l) (flow-place-line (placed-line-place l)))
;; the left end of the line's row of text, and the line's top with the space above it
(define (placed-line-x l) (+ (placed-row-x (placed-line-row l)) (flow-place-x (placed-line-place l))))
(define (placed-line-y l) (+ (placed-row-y (placed-line-row l)) (flow-place-y (placed-line-place l))))
(define (placed-line-top l) (+ (placed-line-y l) (flow-row-space-before (placed-line-line l))))
(define (placed-line-height l) (flow-row-line-height (placed-line-line l)))
(define (placed-line-in-sight? l)
  (define r (placed-line-row l))
  (and (< (placed-line-top l) (placed-row-bottom r)) (> (+ (placed-line-top l) (placed-line-height l)) (placed-row-top r))))

;; ---- by scrolling ---------------------------------------------------------------------------------

(define (scroll-placement f top offset x y from to)
  (define first-row (flow-top-row f (min top (rope-length (text-flow-text f)))))
  ;; up to the row that has from
  (define-values (r0 y0)
    (let up ([r first-row] [at (- y offset)])
      (define above (and (< from 0) (> at from) (flow-row-before f r)))
      (if above (up above (- at (flow-row-height above))) (values r at))))
  (placement f
             (let down ([r r0] [at y0])
               (define next (and r (+ at (flow-row-height r))))
               (cond [(or (not r) (>= at to)) '()]
                     [(<= next from) (down (flow-row-after f r) next)]
                     [else (cons (placed-row r x at from to) (down (flow-row-after f r) next))]))))

;; ---- lines ----------------------------------------------------------------------------------------

(define (line-there? r place)
  (or (not (cut-row? r))
      (let ([bottom (+ (flow-place-y place) (flow-row-space-before (flow-place-line place)) (flow-row-line-height (flow-place-line place)))])
        (and (< (cut-row-over r) bottom) (<= bottom (cut-row-under r))))))
(define (placed-row-lines f r)
  (for/list ([place (in-list (flow-row-places f (placed-row-row r)))] #:when (line-there? r place)) (placed-line place r)))
(define (lines-of p) (append-map (lambda (r) (placed-row-lines (placement-flow p) r)) (placement-rows p)))
;; Whether two of one line are at one place: a line of a merged cell is among the lines of every row that the cell is in.
(define (one-place? a b) (and (= (placed-line-x a) (placed-line-x b)) (< (abs (- (placed-line-y a) (placed-line-y b))) 1/2)))
;; Of ls, placed lines that are all of one line, those that same? says are apart: the one in sight, when one is, and not the other
(define (once ls same?)
  (define-values (in-sight others) (partition placed-line-in-sight? ls))
  (remove-duplicates (append in-sight others) same?))
;; the lines, with those of one line that stands several times made fewer by same?
(define (lines-once ls same?)
  (define by-line (for/fold ([h (hasheq)]) ([l (in-list ls)]) (hash-update h (placed-line-line l) (lambda (all) (cons l all)) '())))
  (cond
    [(= (hash-count by-line) (length ls)) ls]
    [else
     (define kept (for*/hasheq ([(_line all) (in-hash by-line)] [l (in-list (if (null? (cdr all)) all (once (reverse all) same?)))]) (values l #t)))
     (filter (lambda (l) (hash-ref kept l #f)) ls)]))
(define (placement-lines p) (lines-once (lines-of p) one-place?))
(define (placement-text-lines p)
  (sort (lines-once (lines-of p) (lambda (a b) #t)) < #:key (lambda (l) (flow-row-start (placed-line-line l)))))

(define (placement-line-of p place)
  (define mine
    (for/list ([r (in-list (placement-rows p))] #:when (and (eq? (placed-row-row r) (flow-place-row place)) (line-there? r place))) (placed-line place r)))
  (or (findf placed-line-in-sight? mine) (and (pair? mine) (car mine))))

;; ---- points ---------------------------------------------------------------------------------------

(define (placement-row-at p y)
  (define rows (placement-rows p))
  (or (for/first ([r (in-list rows)] #:when (< y (min (row-bottom r) (placed-row-bottom r)))) r)
      (and (pair? rows) (last rows))))
(define (placement-line-at p x y)
  (define r (placement-row-at p y))
  ;; of a row that shows in part, a line in that part
  (define at (and r (- (max (placed-row-top r) (min y (placed-row-bottom r))) (placed-row-y r))))
  (define place (and r (flow-place-in (placement-flow p) (placed-row-row r) (- x (placed-row-x r)) at)))
  (cond
    [(not r) #f]
    [(line-there? r place) (placed-line place r)]
    [else   ; the nearest that is there, in its cell if one is
     (define there (placed-row-lines (placement-flow p) r))
     (define in-cell (filter (lambda (l) (eq? (flow-place-cell (placed-line-place l)) (flow-place-cell place))) there))
     (if (null? there) (placed-line place r) (argmin (lambda (l) (abs (- (flow-place-y (placed-line-place l)) at))) (if (null? in-cell) there in-cell)))]))
(define (placement-position-at p x y)
  (define l (placement-line-at p x y))
  (if l (flow-hit (placement-flow p) (placed-line-line l) (- x (placed-line-x l))) (values #f #f)))

;; ---- positions ------------------------------------------------------------------------------------

(define (placement-caret p pos affinity)
  (define f (placement-flow p))
  (define l (placement-line-of p (flow-place-at f pos affinity)))
  (and l (placed-line-in-sight? l)
       (rect (floor (+ (placed-line-x l) (flow-caret-x f (placed-line-line l) pos affinity))) (placed-line-top l) 1 (placed-line-height l))))

(define (placement-range-rects p from to) ((placement-ranges p) from to))
(define (placement-ranges p)
  (define f (placement-flow p))
  (define lines (filter placed-line-in-sight? (placement-lines p)))
  (define (piece l left width) (rect (+ (placed-line-x l) left) (placed-line-top l) width (placed-line-height l)))
  (lambda (from to)
    (cond
      [(< from to)
       (for*/list ([l (in-list lines)] [s (in-list (flow-spans f (placed-line-line l) from to))]) (piece l (car s) (cdr s)))]
      [(for/last ([l (in-list lines)] #:when (<= (flow-row-start (placed-line-line l)) from (flow-row-end (placed-line-line l)))) l)
       => (lambda (l) (list (piece l (flow-caret-x f (placed-line-line l) from) 0)))]
      [else '()])))

(define (placement-shown p)
  (for*/list ([l (in-list (placement-lines p))] [s (in-list (flow-row-shown (placed-line-line l)))])
    (struct-copy flow-shown s [bounds (rect-translate (flow-shown-bounds s) (placed-line-x l) (placed-line-y l))])))
