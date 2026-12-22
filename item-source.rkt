#lang racket/base
;; Item sources (layer 2; design §11, "one list view"): the data protocol that a list, a tree and,
;; later, a grid share. A source says what the items are and how they nest; it holds no view state.
;; The view keeps which items are open (`expanded`, keys) and asks for the rows that are showing,
;; which for a flat source is free and for a tree is one walk over the open branches.
;;
;;   (list-source items #:label ~a #:icon (const #f) #:key values)    items: a list or a vector
;;   (tree-source roots children #:label ~a #:icon (const #f) #:key values #:leaf? #f)
;;   both also take #:enabled? (item -> boolean), #:detail (item -> string or #f: a menu item's
;;   shortcut), #:separator? (item -> boolean: a line between groups, never selected),
;;   #:cells (item -> list of strings: the second and later columns of a list with columns) and
;;   #:dimmed? (item -> boolean: drawn in the disabled ink, but still chosen like any row) and
;;   #:checked? (item -> #f, 'off or 'on: a check item's state, as a menu's toggles have; #f for
;;   an item that is not a check item)
;;   and what a row means to Copy, Find and commands: #:presents (item -> value, default the item
;;   itself; opaque to Rally) and #:text (item -> string, default its label), read only when asked
;;       children: item -> list, asked only when the item is open (or to see whether it has any,
;;       unless #:leaf? answers that without building them)
;;
;;   (source-rows src expanded) -> rows       expanded: an immutable hash whose keys are open items' keys
;;   (rows-count rs)  (rows-ref rs i) -> row  (rows-index rs key) -> index or #f
;;   (rows-parent-index rs i) -> index of row i's parent, or #f at the top level
;;   row: item key depth kind, kind 'leaf, 'collapsed or 'expanded
;;   (source-label src item)  (source-icon src item)  (source-key src item)  (source-tree? src)
;;   (source-enabled? src item)  (source-detail src item)  (source-separator? src item)
;;   (source-has-separators? src)
;;
;; Keys are compared with equal?, so a key may be a path, a string, a number.
(require racket/contract/base racket/function racket/format)
(define item-fn/c (-> any/c any/c))
(define item-pred/c (-> any/c any/c))
(provide
 (struct-out source-row)
 (contract-out
  [list-source (->* ((or/c list? vector?))
                    (#:label item-fn/c #:icon item-fn/c #:key item-fn/c
                     #:enabled? item-pred/c #:detail item-fn/c #:separator? (or/c #f item-pred/c)
                     #:cells (-> any/c (listof string?)) #:dimmed? item-pred/c
                     #:checked? (-> any/c (or/c #f 'off 'on))
                     #:popup (-> any/c (or/c #f 'closed 'open))
                     #:presents item-fn/c #:text (or/c #f (-> any/c string?)))
                    item-source?)]
  [tree-source (->* (list? (-> any/c list?))
                    (#:label item-fn/c #:icon item-fn/c #:key item-fn/c #:leaf? (or/c #f item-pred/c)
                     #:enabled? item-pred/c #:detail item-fn/c #:separator? (or/c #f item-pred/c)
                     #:cells (-> any/c (listof string?)) #:dimmed? item-pred/c
                     #:checked? (-> any/c (or/c #f 'off 'on))
                     #:popup (-> any/c (or/c #f 'closed 'open))
                     #:presents item-fn/c #:text (or/c #f (-> any/c string?)))
                    item-source?)]
  [item-source? (-> any/c boolean?)]
  [source-tree? (-> item-source? boolean?)]
  [source-enabled? (-> item-source? any/c boolean?)]
  [source-detail (-> item-source? any/c (or/c #f string?))]
  [source-cells (-> item-source? any/c (listof string?))]
  [source-dimmed? (-> item-source? any/c boolean?)]
  [source-checked (-> item-source? any/c (or/c #f 'off 'on))]
  [source-popup (-> item-source? any/c (or/c #f 'closed 'open))]
  [source-presents (-> item-source? any/c any/c)]
  [source-text (-> item-source? any/c string?)]
  [source-separator? (-> item-source? any/c boolean?)]
  [source-has-separators? (-> item-source? boolean?)]
  [source-label (-> item-source? any/c any/c)]
  [source-icon (-> item-source? any/c any/c)]
  [source-key (-> item-source? any/c any/c)]
  [source-children (-> item-source? any/c list?)]
  [source-has-children? (-> item-source? any/c boolean?)]
  [source-roots (-> item-source? list?)]
  [source-rows (-> item-source? (and/c hash? immutable?) rows?)]
  [rows? (-> any/c boolean?)]
  [rows-count (-> rows? exact-nonnegative-integer?)]
  [rows-ref (-> rows? exact-nonnegative-integer? source-row?)]
  [rows-index (-> rows? any/c (or/c #f exact-nonnegative-integer?))]
  [rows-parent-index (-> rows? exact-nonnegative-integer? (or/c #f exact-nonnegative-integer?))]))

(struct item-source (roots children label icon key leaf? tree? enabled? detail separator? cells dimmed? checked presents text popup))
(struct source-row (item key depth kind) #:transparent)

(define (list-source items #:label [label ~a] #:icon [icon (const #f)] #:key [key values]
                     #:enabled? [enabled? (const #t)] #:detail [detail (const #f)] #:separator? [sep? #f]
                     #:cells [cells (const '())] #:dimmed? [dimmed? (const #f)] #:checked? [checked (const #f)] #:popup [popup (const #f)]
                     #:presents [presents values] #:text [text #f])
  (item-source (if (vector? items) items (list->vector items)) (const '()) label icon key (const #t) #f
               enabled? detail sep? cells dimmed? checked presents text popup))

(define (tree-source roots children #:label [label ~a] #:icon [icon (const #f)] #:key [key values]
                     #:leaf? [leaf? #f]
                     #:enabled? [enabled? (const #t)] #:detail [detail (const #f)] #:separator? [sep? #f]
                     #:cells [cells (const '())] #:dimmed? [dimmed? (const #f)] #:checked? [checked (const #f)] #:popup [popup (const #f)]
                     #:presents [presents values] #:text [text #f])
  (item-source (list->vector roots) children label icon key
               (or leaf? (lambda (it) (null? (children it)))) #t enabled? detail sep? cells dimmed? checked presents text popup))

(define (source-enabled? s it) (and ((item-source-enabled? s) it) (not (source-separator? s it))))
(define (source-detail s it) ((item-source-detail s) it))
(define (source-cells s it) ((item-source-cells s) it))
(define (source-dimmed? s it) (and ((item-source-dimmed? s) it) #t))
(define (source-checked s it) ((item-source-checked s) it))
(define (source-popup s it) ((item-source-popup s) it))
(define (source-presents s it) ((item-source-presents s) it))
(define (source-text s it) ((or (item-source-text s) (item-source-label s)) it))
(define (source-separator? s it) (let ([f (item-source-separator? s)]) (and f (f it) #t)))
(define (source-has-separators? s) (and (item-source-separator? s) #t))

(define (source-tree? s) (item-source-tree? s))
(define (source-roots s) (vector->list (item-source-roots s)))
(define (source-label s it) ((item-source-label s) it))
(define (source-icon s it) ((item-source-icon s) it))
(define (source-key s it) ((item-source-key s) it))
(define (source-children s it) ((item-source-children s) it))
(define (source-has-children? s it) (not ((item-source-leaf? s) it)))

;; The rows showing: how many, the row at an index, a key's index and a row's parent, made lazily.
(struct rows (n at [keys #:mutable] parent-of))
(define (rows-count rs) (rows-n rs))
(define (rows-ref rs i) ((rows-at rs) i))
(define (rows-parent-index rs i) ((rows-parent-of rs) i))
(define (rows-index rs key)
  (unless (rows-keys rs)
    (set-rows-keys! rs (for/hash ([i (in-range (rows-n rs))]) (values (source-row-key (rows-ref rs i)) i))))
  (hash-ref (rows-keys rs) key #f))

(define (source-rows s expanded)
  (if (item-source-tree? s) (tree-rows s expanded) (flat-rows s)))

;; A flat source: row i is item i, made when asked, so a list of 100,000 costs nothing up front.
(define (flat-rows s)
  (define v (item-source-roots s))
  (rows (vector-length v)
        (lambda (i) (define it (vector-ref v i)) (source-row it (source-key s it) 0 'leaf))
        #f
        (lambda (i) #f)))

;; A tree: one depth-first walk over the open branches, into a vector of rows and their parents.
(define (tree-rows s expanded)
  (define acc '()) (define parents '()) (define n 0)
  (let walk ([items (source-roots s)] [depth 0] [parent #f])
    (for ([it (in-list items)])
      (define k (source-key s it))
      (define open? (hash-ref expanded k #f))
      (define kind (cond [(not (source-has-children? s it)) 'leaf] [open? 'expanded] [else 'collapsed]))
      (define me n)
      (set! acc (cons (source-row it k depth kind) acc))
      (set! parents (cons parent parents))
      (set! n (add1 n))
      (when (eq? kind 'expanded) (walk (source-children s it) (add1 depth) me))))
  (define rv (list->vector (reverse acc)))
  (define pv (list->vector (reverse parents)))
  (rows n (lambda (i) (vector-ref rv i)) #f (lambda (i) (vector-ref pv i))))
