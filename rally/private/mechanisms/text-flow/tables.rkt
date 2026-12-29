#lang racket/base
;; What the sources say of a range of the text, and the tables of a rich text (rally #363): which one has a place, unless a fold hides it, and
;; where its columns are. The cells are laid out in cells.rkt.
(require racket/list racket/math "../../base/text-lib.rkt" "../../base/rich-text.rkt" "flow.rkt")
(provide decorations-of (struct-out unit) whole-units (struct-out table-layout) line-room table-from table-to table-rows no-tables? nothing-after? table-at
         table-over hides? scaled-margins)

;; ---- decorations ----------------------------------------------------------------------------------

;; Every source's decorations that meet [from, to], in the sources' order.
(define (decorations-of f from to)
  ;; a set made for a longer text, whose owner has not caught up with an edit, may reach past this one's end
  (define (inside? d) (<= (decoration-to d) (rope-length (text-flow-text f))))
  (hash-ref! (text-flow-ranges f) (cons from to)
             (lambda ()
               (append* (for/list ([s (in-list (text-flow-sources f))] [i (in-naturals)])
                          (if (decoration-set? s) (filter inside? (decorations-in s from to)) (answer-of f s i from to)))))))
;; What source i, a procedure, says of [from, to]. A flow asks about many small ranges close to one another, and an
;; answer may cost the reading of a whole line, so a source is asked about blocks of block-size characters, once
;; each, and a range inside one that was asked about is answered from that.
(define block-size 1024)
(define (answer-of f s i from to)
  (define asked (hash-ref (text-flow-ranges f) i '()))
  (define known (findf (lambda (a) (<= (vector-ref a 0) from to (vector-ref a 1))) asked))
  (define answer
    (or known
        (let* ([a (* block-size (quotient from block-size))]
               [b (min (rope-length (text-flow-text f)) (* block-size (add1 (quotient to block-size))))]
               [new (vector a b (s (text-flow-text f) a b))])
          (hash-set! (text-flow-ranges f) i (cons new asked))
          new)))
  (for/list ([d (in-list (vector-ref answer 2))] #:when (and (<= (decoration-from d) to) (>= (decoration-to d) from))) d))

;; The ranges not shown as they are that meet [from, to]: a sorted list of disjoint units. Where two
;; overlap, the one that starts first is shown, the longer of two that start together, and the rest of the other is
;; hidden: a fold over a link is a fold.
(struct unit (from to spec))
(define (whole-units f from to)
  (define ds (for/list ([d (in-list (decorations-of f from to))]
                        #:when (and (eq? (decoration-kind d) 'replace) (< (decoration-from d) (decoration-to d))))
               d))
  (define sorted (sort ds (lambda (a b) (or (< (decoration-from a) (decoration-from b))
                                            (and (= (decoration-from a) (decoration-from b)) (> (decoration-to a) (decoration-to b)))))))
  (reverse
   (for/fold ([out '()]) ([d (in-list sorted)])
     (define a (decoration-from d)) (define b (decoration-to d))
     (define end (if (pair? out) (unit-to (car out)) 0))
     (cond [(and (pair? out) (<= b end)) out]
           [else (cons (unit (max a end) b (and (>= a end) (decoration-spec d))) out)]))))

;; ---- tables -----------------------------------------------------------------------------------------

(define least-column 40)
(define loose-column 120)

;; edges: where each column starts, and where the last one ends, from the text's start on; the table's own indent is before the first. cells: what was laid out, by its place in the table.
;; mirror: #f, or for a table read from the right the place that is as far from its left end as a place counted from the start is from the right.
;; outside, inside: the room for the table's lines, whole pixels: above the first row and below the last, before the first column and after the last;
;; and above each other row and before each other column. margins: (list top end bottom start), in the cells that say none of their own.
(struct table-layout (flow table edges cells block mirror outside inside margins))
;; The room at the k-th place for a line, of n + 1.
(define (line-room l k n) (if (< 0 k n) (table-layout-inside l) (table-layout-outside l)))
(define usual-margins '(3 6 3 6))
(define (scaled-margins said zoom) (for/list ([m (in-list said)]) (exact-round (* zoom m))))
(define (table-from l) (text-table-from (table-layout-table l)))
(define (table-to l) (text-table-to (table-layout-table l)))
(define (table-rows l) (block-rows (table-layout-block l)))

(define (no-tables? f) (or (text-flow-range f) (= 0 (property-set-count (text-flow-properties f)))))
;; The table that has pos, or #f.
(define (table-at f pos)
  (define known (text-flow-tables f))
  (and (not (no-tables? f))
       (or (findf (lambda (l) (and (<= (table-from l) pos) (< pos (table-to l)))) (unbox known))
           (let ([t (read-table f pos)])
             (and t (let ([l (lay-table f t)]) (set-box! known (cons l (unbox known))) l))))))
;; The same, but #f when a fold hides it.
(define (table-over f pos)
  (define l (table-at f pos))
  (and l (not (for/or ([u (in-list (whole-units f (table-from l) (add1 (table-from l))))]) (hides? u l))) l))
(define (hides? u l) (and (<= (unit-from u) (table-from l)) (>= (unit-to u) (sub1 (table-to l)))))

;; last: a rich text and the tables that were read of it, as (cons document tables), or #f. This is the one place that reads
;; a table, which costs a step for each break it has. In the next text those that were read last are taken over, so that a key reads
;; the row it is in at most (tables-follow, rally #439).
(define most-followed 16)
(define (read-table f pos)
  (define cache (text-flow-cache f))
  (define last (unbox (flow-cache-reading cache)))
  (define-values (tables t) (read-again last (rich-text (text-flow-text f) (text-flow-properties f)) pos))
  (set-box! (flow-cache-reading cache) tables)
  t)
(define (read-again last d pos)
  (define same
    (cond [(not last) #f]
          [(and (eq? (rich-text-rope (car last)) (rich-text-rope d)) (eq? (rich-text-properties (car last)) (rich-text-properties d))) last]
          [else (cons d (tables-follow (if (> (length (cdr last)) most-followed) (take (cdr last) most-followed) (cdr last)) (car last) d))]))
  (define known (and same (findf (lambda (t) (and (<= (text-table-from t) pos) (< pos (text-table-to t)))) (cdr same))))
  (define t (or known (text-table-at d pos)))
  (values (cond [known same] [(not t) (or same last)] [same (list* (car same) t (cdr same))] [else (list d t)]) t))

;; Whether the text ends with t and shows nothing behind it. Without its own break the table's end is no line to leave out.
(define (nothing-after? f t)
  (and (not (text-flow-line-after-table? f)) (text-table-break t) (= (text-table-to t) (rope-length (text-flow-text f)))))
(define (lay-table f t)
  (define rows (text-table-row-count t))
  (cache-for! (text-flow-cache f) (* rows (text-table-column-count t)))
  (define b (block (text-table-from t) (text-table-to t) (and (not (nothing-after? f t)) (text-table-to t)) #f (make-vector rows #f)))
  (define zoom (text-flow-zoom f))
  ;; the usual lines are as wide at every zoom, as what a view adds of its own is
  (define-values (outside inside)
    (if (text-table-lines-said? t)
        (let-values ([(a b) (text-table-lines t)]) (define (room line) (if line (max (if (eq? (caddr line) 'double) 3 1) (exact-round (* zoom (car line)))) 0)) (values (room a) (room b)))
        (values 1 1)))
  (define margins (let ([said (text-table-margins t)]) (if said (scaled-margins said zoom) usual-margins)))
  (define width (flow-width-at f (text-table-from t)))
  (define edges (column-edges t width zoom outside))
  (define high (vector-ref edges (sub1 (vector-length edges))))
  (define mirror (and (table-from-right? f t) (if width (max high (exact-floor (- width outside))) high)))
  (define l (table-layout f t edges (make-hasheqv) b mirror outside inside margins))
  (for ([i (in-range rows)])
    (define-values (start end) (text-table-row-place t i))
    (vector-set! (block-rows b) i (table-row b i start (max start end) l #f)))
  l)
;; Whether the first letter in it is read from the right. Of a large table that starts with numbers only so much is looked at.
(define most-looked-at 4000)
(define (table-from-right? f t)
  (define s (rope-ref-string (text-flow-text f) (text-table-from t) (min (text-table-to t) (+ (text-table-from t) most-looked-at))))
  (for/first ([c (in-string s)] #:when (or (char-alphabetic? c) (right-to-left? c))) (right-to-left? c)))
;; A table is as wide as the text at most, less its indent, and one that is narrower may stand in the middle or at the end.
(define (column-edges t width zoom outside)
  (define indent (exact-round (* zoom (text-table-indent t))))
  (define said (map (lambda (w) (and w (* zoom w))) (text-table-column-widths t)))
  (define room (and width (max 1 (- width outside indent))))
  (define open (count not said))
  (define share
    (if room (max least-column (/ (- room (apply + (filter values said))) (max 1 open))) loose-column))
  (define widths (for/list ([w (in-list said)]) (or w share)))
  (define all (apply + widths))
  (define fit (if (and room (> all room)) (/ room all) 1))
  (define left (if room (- room (* fit all)) 0))
  (define start (+ indent (exact-round (case (text-table-align t) [(center) (/ left 2)] [(end) left] [else 0]))))
  (for/fold ([edges (list start)] [x start] #:result (list->vector (reverse edges))) ([w (in-list widths)])
    (define end (+ x (* fit w)))
    (values (cons (exact-round end) edges) end)))
