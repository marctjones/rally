#lang racket/base
;; The grid of a view described as data (layer 4; docs/DESIGN.md §11, C3; rally #407): a grid-view over the cells that the
;; description's author has sent so far.
;;
;;   (make-table)                                 what lives as long as the element: the cells, the person's edits, the source
;;   (table-take! t now before tell)              takes a description's properties; before: the last one's, or #f. (tell id value) reports an event
;;   (table-arguments t now)                      the grid's arguments that are procedures, or the source
;;   (table-settle! t)                            asks for cells and tells what is ready. Not during a layout
;;   (table-leave! t)                             the view goes: what still waits is sent
;;   (table-attach! t el)                         el is the grid-view
;;
;; Cells come in blocks and stay, up to `most-kept`; past that those far from the view go. The cells about the view that are not
;; there are asked for, each place once. A new version forgets every cell: the author's rows or columns are others now.
;;
;; An edit shows at once, over the cells, until the author holds it, as its number says; then it is in the cells, and a block that
;; comes with that says otherwise where the author made something else of it. At most `most-sent` are out without an answer; the
;; ones after that wait, joined into one.
(require racket/list (only-in "../tree/element.rkt" property) "../mechanisms/grid-source.rkt" "../tree/signal.rkt" "../elements/grid-view.rkt" "../mechanisms/cell-look.rkt" "../tree/text-sides.rkt" "../tree/view-values.rkt")
(provide make-table table-take! table-arguments table-attach! table-settle! table-leave! grid-properties)

(define grid-properties '(cells version edit rows columns column-names on-edit on-need))
(define most-kept 200000)

(struct table (cells                              ; (row * most columns + column) -> a string, or a cell
               looks                              ; a style as data -> the cell-style
               revision
               [source #:auto #:mutable] [el #:auto #:mutable] [tell #:auto #:mutable] [on-edit #:auto #:mutable] [on-need #:auto #:mutable]
               [version #:auto #:mutable] [rows #:auto #:mutable] [columns #:auto #:mutable] [names #:auto #:mutable]
               [view #:auto #:mutable]            ; the cells in view, a grid-range, or #f
               [asked #:auto #:mutable]           ; the ranges asked for, newest first
               [number #:auto #:mutable]          ; of the last edit
               [sent #:auto #:mutable]            ; (cons number edits), oldest first: those of this version with no answer
               [waiting #:auto #:mutable]         ; edits not sent
               [ready #:auto #:mutable]           ; cells-edited to tell at the next chance, oldest first
               [begun #:auto #:mutable])          ; the version the cell now being edited was begun on, or #f
  #:auto-value #f)
(struct cell (text kind align style editable?))

(define (make-table)
  (define t (table (make-hasheqv) (make-hash) (signal 0)))
  (set-table-tell! t void) (set-table-version! t 0) (set-table-rows! t 0) (set-table-columns! t 0) (set-table-names! t (vector))
  (set-table-asked! t '()) (set-table-number! t 0) (set-table-sent! t '()) (set-table-waiting! t '()) (set-table-ready! t '())
  (set-table-source! t (source-of t))
  t)
(define (table-attach! t el) (set-table-el! t el))

(define wide (hash-ref description-limits 'columns))
(define (place r c) (+ (* r wide) c))
(define (stored t r c) (hash-ref (table-cells t) (place r c) #f))

;; What the grid reads. A cell not there yet is empty, and can be edited only by an editor that was open on it before.
(define (source-of t)
  (define ((of get default) r c) (let ([x (stored t r c)]) (if (cell? x) (get x) default)))
  (grid-source #:rows (lambda () (table-rows t)) #:columns (lambda () (table-columns t))
               #:cell (lambda (r c)
                        (define x (stored t r c))
                        (or (edited-text t r c x) (cond [(cell? x) (cell-text x)] [x x] [else ""])))
               #:column-label (lambda (c) (if (< c (vector-length (table-names t))) (vector-ref (table-names t) c) (column-letters c)))
               #:cell-kind (of cell-kind 'plain) #:align (of cell-align 'start) #:cell-style (of cell-style* #f)
               #:editable? (lambda (r c)
                             (define x (stored t r c))
                             (or (if (cell? x) (cell-editable? x) (and x #t)) (being-edited? t r c)))
               #:loading? (lambda (r c) (not (or (stored t r c) (edited-text t r c #f))))
               #:revision (table-revision t)))
(define cell-style* cell-style)
(define (being-edited? t r c)
  (define el (table-el t))
  (and el (grid-view-editing? el) (equal? (grid-view-active-cell el) (cons r c))))

;; What the person put in a cell and the author does not hold yet, or #f. x: what is stored.
(define (edited-text t r c x)
  (and (or (pair? (table-waiting t)) (pair? (table-sent t)))
       (not (and (cell? x) (not (cell-editable? x))))
       (or (text-in (table-waiting t) r c)
           (for/or ([s (in-list (reverse (table-sent t)))]) (text-in (cdr s) r c)))))
(define (text-in edits r c)
  (for/fold ([text #f]) ([e (in-list edits)]) (if (within? (car e) r c) (cadr e) text)))
(define (within? range r c) (and (<= (first range) r (third range)) (<= (second range) c (fourth range))))
(define (range->list g) (list (grid-range-top g) (grid-range-left g) (grid-range-bottom g) (grid-range-right g)))

;; ---- what the author sends ----------------------------------------------------------------------------------

(define (table-take! t now before tell)
  (define (given name default) (hash-ref now name default))
  (define version (given 'version 0))
  (set-table-tell! t tell)
  (set-table-on-edit! t (given 'on-edit #f))
  (set-table-on-need! t (given 'on-need #f))
  (define newer? (not (= version (table-version t))))
  (unless before (set-table-number! t (given 'edit 0)))       ; as text-sides.rkt's view-side
  (when newer?
    ;; the edits are for the cells as they were: the author has them, or gets them now, and places them
    (when (pair? (table-waiting t)) (make-ready! t))
    (hash-clear! (table-cells t)) (hash-clear! (table-looks t))
    (set-table-sent! t '()) (set-table-asked! t '())
    (set-table-version! t version))
  (when (given 'lost #f) (set-table-asked! t '()))
  (define rows (given 'rows 0)) (define columns (given 'columns 0))
  (when (or (< rows (table-rows t)) (< columns (table-columns t)))
    (keep-cells! t (lambda (r c) (and (< r rows) (< c columns)))))
  (set-table-rows! t rows) (set-table-columns! t columns)
  (set-table-names! t (list->vector (map string->immutable-string (given 'column-names '()))))
  (for ([part (in-list (given 'earlier '()))])
    (hold! t (car part))
    (store! t (cdr part)))
  (define held? (hold! t (given 'edit 0)))
  (define blocks (given 'cells '()))
  ;; the same blocks again say nothing new, unless an edit went into the cells since
  (unless (and before (not newer?) (not held?) (null? (given 'earlier '())) (equal? blocks (hash-ref before 'cells '())))
    (store! t blocks))
  (when (> (hash-count (table-cells t)) most-kept)
    (define near (and (table-view t) (about t (table-view t))))
    (define sent (for/list ([b (in-list blocks)]) (list (first b) (second b) (+ (first b) (length (third b)) -1) (+ (second b) (apply max 0 (map length (third b))) -1))))
    (keep-cells! t (lambda (r c) (or (and near (within? near r c)) (ormap (lambda (b) (within? b r c)) sent))))
    (set-table-asked! t '()))
  (signal-update! (table-revision t) add1))

(define (keep-cells! t keep?)
  (define cells (table-cells t))
  (for ([k (in-list (hash-keys cells))])
    (define-values (r c) (quotient/remainder k wide))
    (unless (keep? r c) (hash-remove! cells k))))
(define (store! t blocks)
  (for* ([b (in-list blocks)] [(line i) (in-indexed (third b))] [(x j) (in-indexed line)])
    (define r (+ (first b) i)) (define c (+ (second b) j))
    (when (and (< r (table-rows t)) (< c (table-columns t)))
      (hash-set! (table-cells t) (place r c) (made t x)))))
(define (made t x)
  (cond
    [(string? x) (string->immutable-string x)]
    [else
     (define style (cell-data-style x))
     (cell (string->immutable-string (cell-data-text x)) (cell-data-kind x) (cell-data-align x)
           (and style (hash-ref! (table-looks t) style (lambda () (data->cell-style style)))) (cell-data-editable? x))]))
;; The author holds the edits up to number: they go into the cells. Whether there was one.
(define (hold! t number)
  (define-values (held out) (partition (lambda (s) (<= (car s) number)) (table-sent t)))
  (set-table-sent! t out)
  (for* ([s (in-list held)] [e (in-list (cdr s))]) (put! t (first e) (second e)))
  (pair? held))
(define (put! t range text)
  (define cells (table-cells t))
  (define (put-at! k x)
    (cond [(string? x) (hash-set! cells k text)]
          [(and (cell? x) (cell-editable? x)) (hash-set! cells k (struct-copy cell x [text text]))]))
  (define-values (top left bottom right) (apply values range))
  (if (< (* (- bottom top -1) (- right left -1)) (hash-count cells))
      (for* ([r (in-range top (add1 bottom))] [c (in-range left (add1 right))]) (put-at! (place r c) (stored t r c)))
      (for ([k (in-list (hash-keys cells))])
        (define-values (r c) (quotient/remainder k wide))
        (when (within? range r c) (put-at! k (hash-ref cells k))))))

;; ---- what the person does --------------------------------------------------------------------------------------

(define (table-arguments t now)
  (define edits? (hash-ref now 'on-edit #f))
  (hasheq 'source (table-source t)
          'on-edit (and edits? (procedure-for t 'edit (lambda (e) (edit! t (cell-edit-range e) (cell-edit-text e)))))
          'on-clear (and edits? (procedure-for t 'clear (lambda (range) (edit! t range ""))))
          'on-draft (procedure-for t 'draft (lambda (text) (set-table-begun! t (and text (or (table-begun t) (table-version t))))))
          'on-scroll (procedure-for t 'scroll (lambda (range) (set-table-view! t range) (ask! t)))))
;; Made once for a table, so that an argument that says the same is the same.
(define made-for (make-weak-hasheq))
(define (procedure-for t name proc) (hash-ref! (hash-ref! made-for t make-hasheq) name (lambda () proc)))

(define (edit! t range text)
  (define e (list (range->list range) (string->immutable-string text)))
  (define begun (or (table-begun t) (table-version t)))
  (cond
    [(= begun (table-version t))
     (set-table-waiting! t (join (table-waiting t) e))
     (signal-update! (table-revision t) add1)]
    ;; the cells are others since the editor was opened: the author has to place this one
    [else
     (set-table-number! t (add1 (table-number t)))
     (set-table-ready! t (append (table-ready t) (list (cells-edited begun (table-number t) (list e)))))])
  (send! t))
;; An edit takes away those before it that it covers.
(define (join edits e)
  (define-values (top left bottom right) (apply values (first e)))
  (append (filter (lambda (o)
                    (define-values (t l b r) (apply values (first o)))
                    (not (and (<= top t) (<= b bottom) (<= left l) (<= r right))))
                  edits)
          (list e)))
(define (make-ready! t)
  (define n (add1 (table-number t)))
  (set-table-number! t n)
  (set-table-sent! t (append (table-sent t) (list (cons n (table-waiting t)))))
  (set-table-ready! t (append (table-ready t) (list (cells-edited (table-version t) n (table-waiting t)))))
  (set-table-waiting! t '()))
(define (send! t #:all? [all? #f])
  (when (and (pair? (table-waiting t)) (or all? (< (length (table-sent t)) most-sent))) (make-ready! t))
  (define ready (table-ready t))
  (set-table-ready! t '())
  (when (table-on-edit t) (for ([e (in-list ready)]) ((table-tell t) (table-on-edit t) e))))

(define (table-settle! t) (send! t) (ask! t))
(define (table-leave! t) (send! t #:all? #t))

;; ---- asking for cells -------------------------------------------------------------------------------------------

;; The view with as much again above and below it and half to each side, in steps, so that a view which moves a little asks for the
;; same place. In the table, and no more than one description can hold.
(define row-step 64) (define column-step 16)
(define (about t view)
  (define-values (top left bottom right) (apply values (range->list view)))
  (define high (- bottom top -1)) (define across (- right left -1))
  (define (down n step) (* step (quotient (max 0 n) step)))
  (define (up n step end) (min (sub1 end) (+ (down n step) step -1)))
  (define range (list (down (- top high) row-step) (down (- left (quotient across 2)) column-step)
                      (up (+ bottom high) row-step (table-rows t)) (up (+ right (quotient across 2)) column-step (table-columns t))))
  (if (<= (* (- (third range) (first range) -1) (- (fourth range) (second range) -1)) (hash-ref description-limits 'cells))
      range
      (list top left (min bottom (sub1 (table-rows t))) (min right (sub1 (table-columns t))))))
(define (ask! t)
  (define view (table-view t))
  (when (and view (table-on-need t) (< (grid-range-top view) (table-rows t)) (< (grid-range-left view) (table-columns t)))
    (define-values (top left bottom right) (apply values (range->list view)))
    (define half (quotient (- bottom top -1) 2))
    (ask-for! t (list (max 0 (- top half)) left (min (sub1 (table-rows t)) (+ bottom half)) (min (sub1 (table-columns t)) right)) (about t view))
    ;; the frozen rows and columns are in view wherever it is
    (define (frozen name most) (min most (if (table-el t) (property (table-el t) name) 0)))
    (define-values (rows columns) (values (frozen 'frozen-rows top) (frozen 'frozen-columns left)))
    (define-values (last-row last-column) (values (min (sub1 (table-rows t)) bottom) (min (sub1 (table-columns t)) right)))
    (define range (about t view))
    (when (positive? rows) (ask-for! t (list 0 left (sub1 rows) last-column) (list 0 (second range) (sub1 rows) (fourth range))))
    (when (positive? columns) (ask-for! t (list top 0 last-row (sub1 columns)) (list (first range) 0 (third range) (sub1 columns))))
    (when (and (positive? rows) (positive? columns))
      (define corner (list 0 0 (sub1 rows) (sub1 columns)))
      (ask-for! t corner corner))))
;; Asks for range when a cell of `needed` is missing, unless it was asked for.
(define (ask-for! t needed range)
  (define-values (top left bottom right) (apply values range))
  (define asked? (for/or ([a (in-list (table-asked t))]) (and (within? a top left) (within? a bottom right))))
  (unless (or asked?
              (for*/and ([r (in-range (first needed) (add1 (third needed)))] [c (in-range (second needed) (add1 (fourth needed)))]) (stored t r c)))
    (set-table-asked! t (cons range (if (> (length (table-asked t)) 50) (take (table-asked t) 50) (table-asked t))))
    ((table-tell t) (table-on-need t) range)))
