#lang racket/base
;; The rows as the data is now, and the place that the list is scrolled to among them. The two are one matter: rows that change
;; move the place, and the place is found by the rows' heights.
(require "../../base/geom.rkt" "../../tree/element.rkt" "../../mechanisms/item-source.rkt" "../../mechanisms/items.rkt"
         (only-in "../../tree/signal.rkt" signal-observe-weakly! signal-drop) "../../base/row-scroll.rkt" "../row-viewport.rkt" "state.rkt" "kind.rkt")
(provide list-view-rows said-of-none n-rows sep? enabled-row? off-row height-of viewport-of place keep-scroll! key-at)

;; What a list says in place of its rows, when it has none, or #f.
(define (said-of-none el)
  (and (zero? (n-rows el))
       (or (and (rows-arriving? (list-view-rows el)) (property el 'empty-while-arriving)) (property el 'empty))))

;; The rows as the source's data is now. Rows are kept for a source and a set of open rows; where the data
;; says how it changes (items.rkt), they are brought up to date by what changed, a tree's too (#137, #221), so that
;; the rows in view and the selection stay where they are.
(define (list-view-rows el)
  (define src (property el 'source)) (define ex (property el 'expanded))
  (define c (list-state-rows (state el)))
  (define (make!)
    (define rs (source-rows src ex))
    (set-list-state-rows! (state el) (list src ex rs))
    (set-list-state-extents! (state el) #f) (set-list-state-ordinals! (state el) #f)
    (set-list-state-selected-at! (state el) #f)
    (set-list-state-hover! (state el) #f)
    (set-list-state-placed! (state el) '())
    (follow! el rs)
    rs)
  (cond
    [(and c (eq? (car c) src) (eq? (cadr c) ex))
     (define rs (caddr c))
     (define changes (rows-changes! rs))
     (cond [(null? changes) rs]
           [(eq? changes 'reset)
            ;; Too much changed to tell, so where the reader was is found again from the rows that were in view
            ;; (remembered when painted). Those that are still there, in the order they had: the order was kept
            ;; (a search, a tree that changed), and the first of them stays where it was on screen. In another
            ;; order (a sort) a place means nothing: the selected row stays where it was if it was in view, and
            ;; otherwise the list stays as far down as it was.
            (define was (list-state-in-view (state el)))
            (define new (make!))
            (define (again key) (rows-index new key))
            (define survivors
              (if was
                  (for*/list ([(key offset) (in-parallel (in-list (car was)) (in-naturals))] [i (in-value (again key))] #:when i)
                    (cons offset i))
                  '()))
            (define order-kept? (and (pair? survivors) (apply < -1 (map cdr survivors))))
            (define selected (and was (cdr was) (again (cadr was))))
            ;; the row that is first in view (how much of it is above the view stays as it was)
            (define top (cond
                          [order-kept? (and (not (at-start? el)) (max 0 (- (cdar survivors) (caar survivors))))]
                          [selected (max 0 (- selected (cddr was)))]
                          [else #f]))
            (when top (keep-place! el top (kept-shift (kept-of el))))
            (keep-scroll! el)
            new]
           [else
            (changed! el changes)
            ;; a branch that came or went is another signal to hear, or one fewer
            (unless (eq? (rows-watch rs) (list-state-follows (state el))) (follow! el rs))
            rs])]
    ;; a branch was opened or closed: its rows come and go, and the others are not looked at (rally #449)
    [(and c (eq? (car c) src) (rows-open! (caddr c) ex))
     => (lambda (changes)
          (define rs (caddr c))
          (set-list-state-rows! (state el) (list src ex rs))
          (unless (null? changes)
            (changed! el changes)
            (unless (eq? (rows-watch rs) (list-state-follows (state el))) (follow! el rs)))
          rs)]
    [else (make!)]))

;; While el is in a window, a change of the data asks for a frame; the frame reads the rows, which catch up.
(define (follow! el rs)
  (define signals (rows-watch rs))
  ;; data that never changes: nothing to hear, and the link for the rows before these ends
  (when (or (pair? signals) (pair? (list-state-follows (state el))))
    (set-list-state-follows! (state el) signals)
    (link! el 'rows
           (lambda ()
             ;; el is held weakly, as a bound property's observer holds it (tree/element.rkt)
             (define wb (make-weak-box el))
             (define (heard _)
               (define el (weak-box-value wb))
               (if el (invalidate! el (if (measured? el) '(measure paint accessibility) (shown-changed el))) signal-drop))
             (define stops (for/list ([s (in-list signals)]) (signal-observe-weakly! s heard)))
             (lambda () (for-each (lambda (stop) (stop)) stops))))))

;; Whether the list is scrolled to its start.
(define (at-start? el)
  (let ([k (kept-of el)]) (and (< (kept-top k) (across el)) (zero? (kept-shift k)))))

;; The data changed, and the rows with it. The row at the top stays where it is (unless the list is at its start, where what
;; is new at the start shows; and a top row that was moved away leaves the view where it is), the selected row
;; is found where it went, and so is the row under the pointer.
(define (changed! el changes)
  (define st (state el))
  (set-list-state-extents! st #f) (set-list-state-ordinals! st #f)
  (set-list-state-chosen-range! st #f)
  ;; an item that changed inside is the same item: its row's element is made again
  (define updated
    (let loop ([cs changes] [acc '()])
      (cond
        [(null? cs) acc]
        [(eq? (items-change-kind (car cs)) 'update)
         (define c (car cs))
         (if (> (+ (length acc) (items-change-count c)) 256)
             #t            ; more than is worth following one by one: every row in view is asked for again
             (loop (cdr cs)
                   (for/fold ([acc acc]) ([i (in-range (items-change-at c) (+ (items-change-at c) (items-change-count c)))])
                     (define j (for/fold ([j i]) ([later (in-list (cdr cs))]) (and j (items-index-after j later))))
                     (if j (cons j acc) acc))))]
        [else (loop (cdr cs) acc)])))
  (unless (null? updated)
    (define before (list-state-row-views-stale st))
    (set-list-state-row-views-stale! st (if (or (eq? updated #t) (eq? before #t)) #t (append updated before))))
  (define (follow i) (for/fold ([i i]) ([c (in-list changes)]) (and i (items-index-after i c))))
  (define start? (at-start? el))
  (define top
    (for/fold ([t (kept-top (kept-of el))]) ([c (in-list changes)])
      (cond [start? 0]
            [(and (eq? (items-change-kind c) 'move) (< (- t (items-change-at c)) (items-change-count c)) (>= t (items-change-at c))) t]
            [else (or (items-index-after t c) (items-change-at c))])))
  (define hover (list-state-hover st))
  (when hover (set-list-state-hover! st (follow hover)))
  ;; rows the layout placed are where they were until it runs again
  (set-list-state-placed! st (for*/list ([p (in-list (list-state-placed st))] [i (in-value (follow (placed-row-index p)))] #:when i)
                               (placed-row i (placed-row-y p) (placed-row-height p))))
  (define at (list-state-selected-at st))
  (when at
    (define at*
      (if (cdr at)
          (follow (cdr at))
          (arrived el (car at) changes)))     ; no row had the key: only one that is new or changed can
    (cond [(eq? at* 'unknown) (set-list-state-selected-at! st #f)]
          [(or at* (not (cdr at))) (set-list-state-selected-at! st (cons (car at) at*))]
          [else (set-list-state-selected-at! st #f)]))   ; its row is gone; the key may be another row's now
  (keep-place! el top (kept-shift (kept-of el)))
  (keep-scroll! el))

;; Where a row with key is among the rows that changes put in or changed: its index now, #f, or 'unknown
;; when that is more rows than is worth reading one by one.
(define (arrived el key changes)
  (define rs (list-state-rows (state el)))
  (define now (caddr rs))
  (define fresh
    (for/sum ([c (in-list changes)]) (if (memq (items-change-kind c) '(insert update)) (items-change-count c) 0)))
  (cond
    [(> fresh 256) 'unknown]
    [else
     (let loop ([cs changes])
       (cond
         [(null? cs) #f]
         [(memq (items-change-kind (car cs)) '(insert update))
          (define c (car cs))
          (or (for/or ([i (in-range (items-change-at c) (+ (items-change-at c) (items-change-count c)))])
                (define j (for/fold ([j i]) ([later (in-list (cdr cs))]) (and j (items-index-after j later))))
                (and j (< j (rows-count now)) (equal? (source-row-key (rows-ref now j)) key) j))
              (loop (cdr cs)))]
         [else (loop (cdr cs))]))]))

(define (n-rows el) (rows-count (list-view-rows el)))

(define (sep? el i) (source-separator? (src el) (source-row-item (rows-ref (list-view-rows el) i))))
;; Whether row i can be the current one. In a menu one that is off can, where it says why (rally #697): choosing it explains (controls/menu.rkt)
(define (enabled-row? el i)
  (and i (< -1 i (n-rows el))
       (or (source-enabled? (src el) (source-row-item (rows-ref (list-view-rows el) i))) (and (menu? el) (off-row el i) #t))))
;; Why row i is off, or #f
(define (off-row el i)
  (and i (< -1 i (n-rows el)) (source-off-because (src el) (source-row-item (rows-ref (list-view-rows el) i)))))
(define (height-of el)
  (define asked (property el 'row-height))
  (define rs (list-view-rows el))
  (define usual (row-h el))
  (define (item i) (source-row-item (rows-ref rs i)))
  (define rows-height
    (cond
      [(procedure? asked)
       (lambda (i)
         (define h (asked (item i)))
         (unless (and (rational? h) (positive? h))
           (element-error el (raise-arguments-error 'list-view "#:row-height did not give a height, a number more than 0" "item" (item i) "it gave" h)))
         h)]
      [(eq? asked 'content)      ; the rows in view; a guess for another, which only list-view-row-rect asks about
       (define placed (for/hasheqv ([p (in-list (list-state-placed (state el)))]) (values (placed-row-index p) (placed-row-height p))))
       (lambda (i) (hash-ref placed i usual))]
      [else (lambda (i) usual)]))
  (if (source-has-separators? (src el))
      (lambda (i) (if (sep? el i) sep-h (rows-height i)))
      rows-height))

;; The view on the rows, below the headings. h is the list's height: a layout that is about to give it another says which.
(define (viewport-of el [h (rect-h (element-bounds el))])
  (define n (n-rows el))        ; first: changes that the rows have to tell move the place with them
  (define k (kept-of el))
  (define view (- h (rows-top el) (list-pad-of el)))
  (define usual (line-h el))
  (row-viewport el (lines-of el n) (if (tiled? el) (lambda (line) usual) (height-of el)) (max 0 view) (max usual view)
                (quotient (kept-top k) (across el)) (kept-shift k)
                (lambda (line shift) (keep-line! el line shift))
                (lambda () (invalidate! el (shown-changed el)))
                (content-height? el)))
;; Keeps the line that is first in view, which for tiles is one of several items. The item that was kept stays while its line does, so that a
;; window made narrower and wide again shows what it did.
(define (keep-line! el line shift)
  (define n (across el))
  (define top (kept-top (kept-of el)))
  (keep-place! el (if (and (positive? line) (= line (quotient top n))) top (* line n)) shift))
;; -> top, shift: kept to what there is to scroll now, in lines
(define (place el) (viewport-place (viewport-of el)))
;; After the rows changed: no further than there is to scroll.
(define (keep-scroll! el)
  (unless (or (measured? el) (content-height? el)) (call-with-values (lambda () (place el)) (lambda (t s) (keep-line! el t s)))))
(define (key-at el i) (source-row-key (rows-ref (list-view-rows el) i)))
