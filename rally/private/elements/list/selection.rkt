#lang racket/base
;; The current row, the rows chosen (rally #218) and the branches that are open: what a press or a key changes of them.
(require racket/set racket/string "../../tree/element.rkt" "../../mechanisms/item-source.rkt" "../../mechanisms/row-selection.rkt"
         "../../tree/row-texts.rkt" "../copy-rows.rkt" "state.rkt" "kind.rkt" "rows.rkt" "scroll.rkt")
(provide selected-index selected-row? choose-only! choose-toggle! choose-all! row-line texts-of can-copy? copy! select-index! list-view-select! list-view-expand!
  activate! toggle!)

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
;; What is chosen, as the value that row-selection.rkt works on; the element's properties and state keep its parts.
(define (chosen el)
  (row-selection (property el 'selected) (property el 'selected-keys) (kept-anchor (kept-of el)) (list-state-chosen-range (state el))))
(define (take-chosen! el s)
  (keep-anchor! el (row-selection-anchor s))
  (set-list-state-chosen-range! (state el) (row-selection-range s))
  (set-keys! el (row-selection-keys s)))
(define (choose! el i how)
  (take-chosen! el (selection-go (chosen el) (src el) (list-view-rows el) i how #:current-index (and (eq? how 'to) (selected-index el)))))
;; The row is the only one chosen, and the anchor of a range to come.
(define (choose-only! el i) (choose! el i 'only))
;; The row joins the chosen or leaves them, and is the anchor.
(define (choose-toggle! el i) (choose! el i 'toggle))
(define (choose-all! el) (take-chosen! el (selection-all (chosen el) (src el) (list-view-rows el))))
;; Where the chosen rows are, in their order: the current row in a list where one is chosen.
(define (chosen-indices el) (selection-indices (chosen el) (list-view-rows el) (many? el)))

;; ---- the rows as text, those out of view too (tree/row-texts.rkt; rally #409, #466) ---------------------------------
(define (item-at el i) (source-row-item (rows-ref (list-view-rows el) i)))
(define (row-cells el item) (source-copy-cells (src el) item (and (columns el) #t)))
(define (row-line el item) (string-join (row-cells el item) "\t"))
(define (texts-of el which)
  (define at
    (case which
      [(chosen) (list->vector (chosen-indices el))]
      [else (and (source-has-separators? (src el)) (for/vector ([i (in-range (n-rows el))] #:unless (sep? el i)) i))]))
  (define (index i) (if at (vector-ref at i) i))
  (row-texts (if at (vector-length at) (n-rows el)) (lambda (i) (key-at el (index i))) (lambda (i) (row-cells el (item-at el (index i))))))
;; A menu, a strip of tabs and a choice's list have nothing to copy.
(define (can-copy? el)
  (and (property el 'copy) (not (measured? el)) (if (many? el) (not (set-empty? (property el 'selected-keys))) (selected-index el)) #t))
(define (copy! el)
  (and (can-copy? el) (copy-chosen! el (lambda () (for/list ([i (in-list (chosen-indices el))]) (item-at el i))))))

(define (select-index! el i #:choose [how 'only])
  (define n (n-rows el))
  (when (and (many? el) (positive? n)) (choose! el (max 0 (min (sub1 n) i)) how))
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
