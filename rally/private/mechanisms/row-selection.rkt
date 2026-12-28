#lang racket/base
;; Which rows are chosen (layer 2; docs/DESIGN.md §8; rally #218, #466): an immutable value and what a press or a key makes of
;; it. It knows the rows (item-source.rkt) and no element, so a list keeps it in its properties and any other view of rows may
;; keep it where it likes.
;;
;;   (row-selection current keys anchor range)
;;       current   the key of the row that the keyboard is on, or #f
;;       keys      an immutable set of the keys chosen, for a view that lets several be
;;       anchor    the key a range is chosen from, or #f
;;       range     what the last range chosen was made of (below), or #f. It is only for speed
;;   (selection-go s source rows i how)   the row at i becomes the current one, and how says what is chosen with it:
;;       'only     that row alone, and it is the anchor
;;       'toggle   it joins the chosen or leaves them, and is the anchor
;;       'to       the rows from the anchor to it; with no anchor, or one whose row has gone, from the current row
;;       'keep     those that were: for a view where one row is chosen, which is its current one
;;       s itself when the row can't be chosen: it is disabled or a separator, or not there
;;   (selection-all s source rows)        every row that can be chosen; the current row stays
;;   (selection-indices s rows many?)     where the chosen rows are, in the rows' order: with many?, those of keys, else the
;;       current one. A chosen row that is in a closed branch is none of the rows, so it isn't among them
(require "../base/contract.rkt" racket/set "item-source.rkt")
(provide
 (contract-out
  [struct row-selection ([current any/c] [keys keys/c] [anchor any/c] [range any/c])]
  [keys/c flat-contract?]
  [selection-go (->* (row-selection? item-source? rows? exact-integer? (or/c 'only 'toggle 'to 'keep))
                     (#:current-index (or/c #f exact-nonnegative-integer?))
                     row-selection?)]
  [selection-all (-> row-selection? item-source? rows? row-selection?)]
  [selection-indices (-> row-selection? rows? any/c (listof exact-nonnegative-integer?))]))

;; an immutable set that compares with equal?: checked without a walk of its members, which may be every row
(define keys/c (flat-named-contract 'immutable-set-of-keys (lambda (v) (and (set? v) (set-equal? v) (not (set-mutable? v)) (not (set-weak? v))))))

(struct row-selection (current keys anchor range) #:transparent)
;; keys were made of the rows of `rows` from lo up to but not hi.
(struct made-of (rows keys lo hi))

(define (key-at rows i) (source-row-key (rows-ref rows i)))
(define (choosable? source rows i)
  (and (< -1 i (rows-count rows)) (source-enabled? source (source-row-item (rows-ref rows i)))))    ; a separator never is

;; current-index: where the current row is, for a caller that knows; else it is looked up when it is needed.
(define (selection-go s source rows i how #:current-index [at #f])
  (cond
    [(not (choosable? source rows i)) s]
    [else
     (define key (key-at rows i))
     (define keys (row-selection-keys s))
     (define chosen
       (case how
         [(only) (row-selection key (set key) key #f)]
         [(toggle) (row-selection key (if (set-member? keys key) (set-remove keys key) (set-add keys key)) key #f)]
         [(to)
          (define anchor (row-selection-anchor s))
          (define kept (and anchor (rows-index rows anchor)))
          (define from (or kept at (and (row-selection-current s) (rows-index rows (row-selection-current s)))))
          (if from
              (choose-between (if kept s (struct-copy row-selection s [anchor (key-at rows from)])) source rows from i)
              (row-selection key (set key) key #f))]
         [else s]))
     (struct-copy row-selection chosen [current key])]))

(define (selection-all s source rows)
  (define n (rows-count rows))
  (if (zero? n) (struct-copy row-selection s [keys (set)] [range #f]) (choose-between s source rows 0 (sub1 n))))

;; The rows from one to another, both among them, are the chosen. While the rows and the keys are still those that the last
;; range left, the next set is made from it by the rows that join and leave, so that Shift with an arrow costs one row however
;; many are chosen (rally #328).
(define (choose-between s source rows one other)
  (define lo (min one other)) (define hi (add1 (max one other)))
  (define (add keys from to)
    (for/fold ([keys keys]) ([j (in-range from to)] #:when (choosable? source rows j)) (set-add keys (key-at rows j))))
  (define (take-away keys from to) (for/fold ([keys keys]) ([j (in-range from to)]) (set-remove keys (key-at rows j))))
  (define was (row-selection-range s))
  (define keys
    (cond
      [(and was (eq? (made-of-rows was) rows) (eq? (made-of-keys was) (row-selection-keys s))
            (< lo (made-of-hi was)) (< (made-of-lo was) hi))      ; they share a row
       (define lo0 (made-of-lo was)) (define hi0 (made-of-hi was))
       (add (add (take-away (take-away (made-of-keys was) lo0 lo) hi hi0) lo lo0) hi0 hi)]
      [else (add (set) lo hi)]))
  (struct-copy row-selection s [keys keys] [range (made-of rows keys lo hi)]))

(define (selection-indices s rows many?)
  (define keys (row-selection-keys s))
  (cond
    [(not many?) (one-index rows (row-selection-current s))]
    [(set-empty? keys) '()]
    [(= (set-count keys) 1) (one-index rows (set-first keys))]
    [else (for/list ([i (in-range (rows-count rows))] #:when (set-member? keys (key-at rows i))) i)]))
(define (one-index rows key)
  (define i (and key (rows-index rows key)))
  (if i (list i) '()))
