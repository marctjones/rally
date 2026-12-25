#lang racket/base
;; A table that is taken over from one text to the next (tables-follow, rally #439) is what reading it afresh gives, after any edits, and
;; typing in a cell or above the table does not read the table again.
(require rackunit racket/list "random-text.rkt" "../rally/private/base/text-lib.rkt" "../rally/private/base/rich-text.rkt")

;; All there is to ask of a table
(define (all-of t)
  (define-values (rows columns) (values (text-table-rows t) (text-table-column-count t)))
  (list (text-table-from t) (text-table-to t) (text-table-properties t) (text-table-column-widths t) rows
        (for*/list ([r (in-range (length rows))] [c (in-range columns)]) (text-table-cell-ref t r c))
        (for/list ([pos (in-range (max 0 (- (text-table-from t) 2)) (+ 2 (text-table-to t)))]) (text-table-cell-at t pos))
        (for/list ([r (in-range (text-table-row-count t))]) (call-with-values (lambda () (text-table-row-place t r)) list))))
(define (tables-of d)
  (let loop ([pos 0])
    (define t (and (<= pos (rope-length (rich-text-rope d))) (text-table-at d pos)))
    (define line (rope-offset->line (rich-text-rope d) pos))
    (cond [t (cons t (loop (text-table-to t)))]
          [(< line (rope-line-count (rich-text-rope d))) (loop (rope-line->offset (rich-text-rope d) (add1 line)))]
          [else '()])))
;; Typing, which leaves the breaks alone, as a view does it: with what the text around it says
(define (typed d)
  (define t (rich-text-rope d))
  (define-values (at s) (values (random (add1 (rope-length t))) (list-ref '("" "x" "ab c" "\r") (random 4))))
  (define end (min (rope-line-end t (rope-offset->line t at)) (+ at (random 6))))
  (define c (changes (rope-length t) (list (list at (max at end) s))))
  (rich-text (changes-apply c t) (property-set-map (rich-text-properties d) c)))

(test-case "taken over through random edits, a table is what it reads as"
  (define-values (kept lost)
    (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
      (random-seed 439)
      (for*/fold ([kept 0] [lost 0]) ([_ 60])
        (define start (for/fold ([d (doc (some-text))]) ([_ 12]) (let-values ([(d* _c) (random-edit d)]) d*)))
        (for/fold ([d start] [tables (tables-of start)] [kept kept] [lost lost] #:result (values kept lost)) ([_ 60])
          (define next (if (zero? (random 4)) (let-values ([(d* _c) (random-edit d)]) d*) (typed d)))
          (define followed (tables-follow tables d next))
          (define read (tables-of next))
          (for ([t (in-list followed)])
            (define same (findf (lambda (r) (= (text-table-from r) (text-table-from t))) read))
            (check-true (and same #t) "it is a table still")
            (check-equal? (all-of t) (all-of same))
            ;; a cell is one object in every place it is seen in, which what lays a table out goes by
            (for ([c (in-list (append-map text-table-row-cells (text-table-rows t)))])
              (check-eq? (text-table-cell-ref t (text-table-cell-row c) (text-table-cell-column c)) c)))
          (define missing (filter (lambda (r) (not (findf (lambda (t) (= (text-table-from r) (text-table-from t))) followed))) read))
          (values next (append followed missing) (+ kept (length followed)) (+ lost (length missing)))))))
  ;; torn tables, which the random edits make too, are always read again
  (check-true (> kept 1000) (format "~a taken over, ~a read again" kept lost)))

(test-case "what is typed in a cell or above the table, bold or not, reads no table again, and a break does"
  (define-values (c _s) (insert-table (doc "above\nbelow") 6 (table-text (for/list ([r 40]) (for/list ([c 3]) (format "~a:~a" r c))))))
  (define-values (d _back) (change-apply c (doc "above\nbelow")))
  (define t (text-table-at d 6))
  (define (edit d at s [key #f])
    (define c (changes-single (rope-length (rich-text-rope d)) at at s))
    (define ps (property-set-map (rich-text-properties d) c))
    (rich-text (changes-apply c (rich-text-rope d)) (if key (property-set-put ps at (+ at (string-length s)) key #t) ps)))
  (define cell (text-table-cell-from (text-table-cell-ref t 20 1)))
  (for ([next (list (edit d cell "x") (edit d cell "x" 'bold) (edit d 2 "x") (edit d 2 "x\ny") (edit d (+ 2 (text-table-to t)) "z\n"))])
    (check-equal? (map all-of (tables-follow (list t) d next)) (map all-of (tables-of next))))
  (check-equal? (tables-follow (list t) d (edit d cell "\n")) '())
  (check-equal? (tables-follow (list t) d (rich-text (rich-text-rope d) (property-set-put (rich-text-properties d) (sub1 (text-table-to t)) (text-table-to t) 'ends 'row))) '()))
