#lang racket/base
;; What the sources say of a range of the text, and the tables of a rich text (rally #363): which one has a place, unless a fold hides it, and
;; where its columns are. The cells are laid out in cells.rkt.
(require racket/list racket/math "../../base/text-lib.rkt" "../../base/rich-text.rkt" "flow.rkt")
(provide decorations-of (struct-out unit) whole-units rule (struct-out table-layout) table-from table-to table-rows no-tables? table-at
         table-over hides?)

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

(define rule 1)              ; the lines between cells: one above each row and before each column, and one after the last
(define least-column 40)
(define loose-column 120)

;; edges: where each column starts, and where the last one ends. cells: what was laid out, by its place in the table.
;; mirror: #f, or for a table read from the right the place that is as far from its left end as a place counted from the start is from the right.
(struct table-layout (flow table edges cells block mirror))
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

(define (lay-table f t)
  (define rows (text-table-row-count t))
  (define b (block (text-table-from t) (text-table-to t) (text-table-to t) #f (make-vector rows #f)))
  (define edges (column-edges t (text-flow-width f) (text-flow-zoom f)))
  (define high (vector-ref edges (sub1 (vector-length edges))))
  (define mirror (and (table-from-right? f t) (if (text-flow-width f) (max high (exact-floor (- (text-flow-width f) rule))) high)))
  (define l (table-layout f t edges (make-hasheqv) b mirror))
  (for ([i (in-range rows)])
    (define-values (start end) (text-table-row-place t i))
    (vector-set! (block-rows b) i (table-row b i start (max start end) l #f)))
  l)
;; Whether the first letter in it is read from the right. Of a large table that starts with numbers only so much is looked at.
(define most-looked-at 4000)
(define (table-from-right? f t)
  (define s (rope-ref-string (text-flow-text f) (text-table-from t) (min (text-table-to t) (+ (text-table-from t) most-looked-at))))
  (for/first ([c (in-string s)] #:when (or (char-alphabetic? c) (right-to-left? c))) (right-to-left? c)))
(define (column-edges t width zoom)
  (define said (map (lambda (w) (and w (* zoom w))) (text-table-column-widths t)))
  (define room (and width (max 1 (- width rule))))
  (define open (count not said))
  (define share
    (if room (max least-column (/ (- room (apply + (filter values said))) (max 1 open))) loose-column))
  (define widths (for/list ([w (in-list said)]) (or w share)))
  (define all (apply + widths))
  (define fit (if (and room (> all room)) (/ room all) 1))
  (for/fold ([edges '(0)] [x 0] #:result (list->vector (reverse edges))) ([w (in-list widths)])
    (define end (+ x (* fit w)))
    (values (cons (exact-round end) edges) end)))
