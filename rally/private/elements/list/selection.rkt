#lang racket/base
;; The current row, the rows chosen (rally #218) and the branches that are open: what a press or a key changes of them.
(require racket/contract/base racket/set  "../../tree/element.rkt" "../../mechanisms/item-source.rkt"
         "state.rkt" "kind.rkt" "rows.rkt" "scroll.rkt")
(provide keys/c selected-index selected-row? choose-only! choose-toggle! choose-all! select-index! list-view-select! list-view-expand!
  activate! toggle!)

;; an immutable set that compares with equal?: checked without a walk of its members, which may be every row
(define keys/c (flat-named-contract 'immutable-set-of-keys (lambda (v) (and (set? v) (set-equal? v) (not (set-mutable? v)) (not (set-weak? v))))))
;; The selected row's index. It is remembered with its key (#f: no row has the key) and checked against the
;; row now there, so a change of the data that moved it (changed!) costs nothing, and only a key that is new
;; is looked up.
(define (selected-index el)
  (define k (property el 'selected))
  (define rs (list-view-rows el))
  (define at (list-state-selected-at (state el)))
  (cond
    [(not k) #f]
    [(and at (equal? (car at) k) (not (cdr at))) #f]      ; known to be no row's key
    [(and at (equal? (car at) k) (< (cdr at) (rows-count rs)) (equal? (source-row-key (rows-ref rs (cdr at))) k)) (cdr at)]
    [else
     (define i (rows-index rs k))
     (set-list-state-selected-at! (state el) (cons k i))
     i]))
(define (selected-row? el i key sel) (if (many? el) (set-member? (property el 'selected-keys) key) (eqv? i sel)))
(define (set-keys! el keys)
  (unless (equal? keys (property el 'selected-keys))
    (set-uncontrolled! el 'selected-keys keys)
    (invalidate! el (shown-changed el))
    (run-callback! el 'on-select-keys keys)))
(define (can-choose? el i) (and (enabled-row? el i) (not (sep? el i))))
;; The row is the current one and the only one chosen, and the anchor of a range to come.
(define (choose-only! el i)
  (when (can-choose? el i)
    (keep-anchor! el (key-at el i))
    (set-keys! el (set (key-at el i)))))
;; The row joins the chosen or leaves them, and is the anchor.
(define (choose-toggle! el i)
  (when (can-choose? el i)
    (define key (key-at el i)) (define keys (property el 'selected-keys))
    (keep-anchor! el key)
    (set-keys! el (if (set-member? keys key) (set-remove keys key) (set-add keys key)))))
;; The rows from one to another, both among them, are the chosen. The state's chosen-range remembers which
;; rows, by their places, the last such set was made of. While those rows and that set are still the list's, the next
;; set is made from it by the rows that join and leave, so that Shift with an arrow costs one row however many are
;; chosen (rally #328).
(define (choose-between! el one other)
  (define lo (min one other)) (define hi (add1 (max one other)))
  (define rs (list-view-rows el)) (define s (src el))
  (define (add keys from to)
    (for*/fold ([keys keys]) ([j (in-range from to)] [r (in-value (rows-ref rs j))] [it (in-value (source-row-item r))]
                              #:when (and (source-enabled? s it) (not (source-separator? s it))))
      (set-add keys (source-row-key r))))
  (define (take-away keys from to) (for/fold ([keys keys]) ([j (in-range from to)]) (set-remove keys (source-row-key (rows-ref rs j)))))
  (define was (list-state-chosen-range (state el)))
  (define keys
    (cond
      [(and was (eq? (chosen-range-rows was) rs) (eq? (chosen-range-keys was) (property el 'selected-keys))
            (< lo (chosen-range-hi was)) (< (chosen-range-lo was) hi))      ; they share a row
       (define lo0 (chosen-range-lo was)) (define hi0 (chosen-range-hi was))
       (add (add (take-away (take-away (chosen-range-keys was) lo0 lo) hi hi0) lo lo0) hi0 hi)]
      [else (add (set) lo hi)]))
  (set-list-state-chosen-range! (state el) (chosen-range rs keys lo hi))
  (set-keys! el keys))
(struct chosen-range (rows keys lo hi))   ; from lo up to but not hi
;; Chooses the rows from the anchor to row i.
;; (With no anchor yet, or one whose row has gone, the range is from the current row.)
(define (choose-to! el i)
  (define anchor (or (let ([k (kept-anchor (kept-of el))]) (and k (rows-index (list-view-rows el) k)))
                     (let ([sel (selected-index el)])
                       (when sel (keep-anchor! el (key-at el sel)))
                       sel)))
  (cond
    [(not anchor) (choose-only! el i)]
    [else
     (choose-between! el anchor i)]))
(define (choose-all! el)
  (define n (n-rows el))
  (if (zero? n) (set-keys! el (set)) (choose-between! el 0 (sub1 n))))

(define (select-index! el i #:choose [choose 'only])
  (when (many? el)
    (define n (n-rows el))
    (when (positive? n)
      (define i* (max 0 (min (sub1 n) i)))
      (case choose [(only) (choose-only! el i*)] [(toggle) (choose-toggle! el i*)] [(to) (choose-to! el i*)] [else (void)])))
  (make-current! el i))
(define (make-current! el i)
  (define n (n-rows el))
  (when (positive? n)
    (define i* (max 0 (min (sub1 n) i)))
    (when (enabled-row? el i*)
      (define r (rows-ref (list-view-rows el) i*))
      (scroll-to-index! el i*)
      (unless (equal? (source-row-key r) (property el 'selected))
        (set-uncontrolled! el 'selected (source-row-key r))
        (invalidate! el (shown-changed el))
        (run-callback! el 'on-select (source-row-item r))))))

;; Selects the row with key, as a click would, and brings it into view; #f when no showing row has it
;; (a branch above it is closed, say) or it cannot be selected.
(define (list-view-select! el key)
  (define i (rows-index (list-view-rows el) key))
  (and i (enabled-row? el i) (begin (select-index! el i) #t)))

(define (list-view-expand! el key open?)
  (define ex (property el 'expanded))
  (unless (eq? (and (hash-ref ex key #f) #t) open?)
    (define rs (list-view-rows el))
    (define i (rows-index rs key))
    (define sel (selected-index el))
    (when (and (not open?) i sel (> sel i) (descends? rs sel i))
      (set-uncontrolled! el 'selected key))
    (set-uncontrolled! el 'expanded (if open? (hash-set ex key #t) (hash-remove ex key)))
    (invalidate! el '(measure paint accessibility))
    (keep-scroll! el)
    (when i (run-callback! el 'on-expand (source-row-item (rows-ref rs i)) open?))))

(define (descends? rs i ancestor)
  (let loop ([p (rows-parent-index rs i)]) (and p (or (= p ancestor) (loop (rows-parent-index rs p))))))

(define (activate! el i)
  (when (and i (enabled-row? el i))
    (run-callback! el 'on-activate (source-row-item (rows-ref (list-view-rows el) i)))))

(define (toggle! el i)
  (define r (rows-ref (list-view-rows el) i))
  (unless (eq? (source-row-kind r) 'leaf) (list-view-expand! el (source-row-key r) (eq? (source-row-kind r) 'collapsed))))
