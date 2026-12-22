#lang racket/base
;; Item sources (layer 2; design §11, "one list view"): the data protocol that a list, a tree and,
;; later, a grid share. A source says what the items are and how they nest; it holds no view state.
;; The view keeps which items are open (`expanded`, keys) and asks for the rows that are showing,
;; which for a flat source is free and for a tree is one walk over the open branches.
;;
;;   (list-source items #:label ~a #:icon (const #f) #:key values)    items: a list, or anything that
;;       follows items.rkt's gen:items (a vector, a treelist, a mutable-items, a struct of one's own)
;;   (tree-source roots children #:label ~a #:icon (const #f) #:key values #:leaf? #f)   roots, and what
;;       children gives, are items too
;;   The data is read where it is: nothing is copied but a list, once. Where it says how it changes
;;   (items-revision), the rows follow: rows-changes! tells a view what happened since it last asked.
;;   both also take #:enabled? (item -> boolean), #:detail (item -> string or #f: a menu item's
;;   shortcut), #:separator? (item -> boolean: a line between groups, never selected),
;;   #:cells (item -> list of strings: the second and later columns of a list with columns) and
;;   #:dimmed? (item -> boolean: drawn in the disabled ink, but still chosen like any row) and
;;   #:checked? (item -> #f, 'off or 'on: a check item's state, as a menu's toggles have; #f for
;;   an item that is not a check item) and #:mnemonic (item -> the place in its label of the letter that runs it, or #f:
;;   a view with show-mnemonics underlines it)
;;   and what a row means to Copy, Find and commands: #:presents (item -> value, default the item
;;   itself; opaque to Rally) and #:text (item -> string, default its label), read only when asked
;;       children: item -> list, asked only when the item is open (or to see whether it has any,
;;       unless #:leaf? answers that without building them)
;;
;;   (source-rows src expanded) -> rows       expanded: an immutable hash whose keys are open items' keys
;;   (rows-changes! rs) -> '() when rs is as the data is now; a list of items-change values when a flat
;;       source's data changed in ways that can be told, after which rs is current again; 'reset when rs is
;;       to be made again (a tree's data changed, or too much to tell)
;;   (rows-watch rs) -> the signals that change when the data under rs does
;;   (rows-count rs)  (rows-ref rs i) -> row  (rows-index rs key) -> index or #f
;;   (rows-parent-index rs i) -> index of row i's parent, or #f at the top level
;;   row: item key depth kind, kind 'leaf, 'collapsed or 'expanded
;;   (source-label src item)  (source-icon src item)  (source-key src item)  (source-tree? src)
;;   (source-enabled? src item)  (source-detail src item)  (source-separator? src item)
;;   (source-has-separators? src)
;;
;; Keys are compared with equal?, so a key may be a path, a string, a number.
(require racket/contract/base racket/function racket/format racket/fixnum "items.rkt" (only-in "signal.rkt" signal? signal-peek))
(define item-fn/c (-> any/c any/c))
(define item-pred/c (-> any/c any/c))
(provide
 (struct-out source-row)
 (contract-out
  [list-source (->* ((or/c list? items?))
                    (#:label item-fn/c #:icon item-fn/c #:key item-fn/c
                     #:enabled? item-pred/c #:detail item-fn/c #:separator? (or/c #f item-pred/c)
                     #:cells (-> any/c (listof string?)) #:dimmed? item-pred/c
                     #:checked? (-> any/c (or/c #f 'off 'on))
                     #:popup (-> any/c (or/c #f 'closed 'open)) #:mnemonic (-> any/c (or/c #f exact-nonnegative-integer?))
                     #:presents item-fn/c #:text (or/c #f (-> any/c string?)))
                    item-source?)]
  [tree-source (->* ((or/c list? items?) (-> any/c (or/c list? items?)))
                    (#:label item-fn/c #:icon item-fn/c #:key item-fn/c #:leaf? (or/c #f item-pred/c)
                     #:enabled? item-pred/c #:detail item-fn/c #:separator? (or/c #f item-pred/c)
                     #:cells (-> any/c (listof string?)) #:dimmed? item-pred/c
                     #:checked? (-> any/c (or/c #f 'off 'on))
                     #:popup (-> any/c (or/c #f 'closed 'open)) #:mnemonic (-> any/c (or/c #f exact-nonnegative-integer?))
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
  [source-mnemonic (-> item-source? any/c (or/c #f exact-nonnegative-integer?))]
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
  [rows-changes! (-> rows? (or/c 'reset (listof items-change?)))]
  [rows-watch (-> rows? (listof signal?))]
  [rows-arriving? (-> rows? boolean?)]
  [rows-count (-> rows? exact-nonnegative-integer?)]
  [rows-ref (-> rows? exact-nonnegative-integer? source-row?)]
  [rows-index (-> rows? any/c (or/c #f exact-nonnegative-integer?))]
  [rows-parent-index (-> rows? exact-nonnegative-integer? (or/c #f exact-nonnegative-integer?))]))

(struct item-source (roots children label icon key leaf? tree? enabled? detail separator? cells dimmed? checked presents text popup mnemonic))
(struct source-row (item key depth kind) #:transparent)

(define (list-source items #:label [label ~a] #:icon [icon (const #f)] #:key [key values]
                     #:enabled? [enabled? (const #t)] #:detail [detail (const #f)] #:separator? [sep? #f]
                     #:cells [cells (const '())] #:dimmed? [dimmed? (const #f)] #:checked? [checked (const #f)] #:popup [popup (const #f)]
                     #:mnemonic [mnemonic (const #f)]
                     #:presents [presents values] #:text [text #f])
  (item-source (as-items items) (const '()) label icon key (const #t) #f
               enabled? detail sep? cells dimmed? checked presents text popup mnemonic))

(define (tree-source roots children #:label [label ~a] #:icon [icon (const #f)] #:key [key values]
                     #:leaf? [leaf? #f]
                     #:enabled? [enabled? (const #t)] #:detail [detail (const #f)] #:separator? [sep? #f]
                     #:cells [cells (const '())] #:dimmed? [dimmed? (const #f)] #:checked? [checked (const #f)] #:popup [popup (const #f)]
                     #:mnemonic [mnemonic (const #f)]
                     #:presents [presents values] #:text [text #f])
  (item-source (as-items roots) children label icon key
               (or leaf? (lambda (it) (zero? (items-count (children it))))) #t enabled? detail sep? cells dimmed? checked presents text popup mnemonic))

;; A list is copied into a vector once, so reading by position is fast; anything else is read where it is.
(define (as-items xs) (if (list? xs) (list->vector xs) xs))

(define (source-enabled? s it) (and ((item-source-enabled? s) it) (not (source-separator? s it))))
(define (source-detail s it) ((item-source-detail s) it))
(define (source-cells s it) ((item-source-cells s) it))
(define (source-dimmed? s it) (and ((item-source-dimmed? s) it) #t))
(define (source-checked s it) ((item-source-checked s) it))
(define (source-popup s it) ((item-source-popup s) it))
(define (source-mnemonic s it) ((item-source-mnemonic s) it))
(define (source-presents s it) ((item-source-presents s) it))
(define (source-text s it) ((or (item-source-text s) (item-source-label s)) it))
(define (source-separator? s it) (let ([f (item-source-separator? s)]) (and f (f it) #t)))
(define (source-has-separators? s) (and (item-source-separator? s) #t))

(define (source-tree? s) (item-source-tree? s))
(define (source-roots s) (items->list (item-source-roots s)))
(define (source-label s it) ((item-source-label s) it))
(define (source-icon s it) ((item-source-icon s) it))
(define (source-key s it) ((item-source-key s) it))
(define (source-children s it) (items->list ((item-source-children s) it)))
(define (source-has-children? s it) (not ((item-source-leaf? s) it)))

;; The rows showing: how many, the row at an index, a key's index and a row's parent, made lazily.
;; n: a thunk, since a flat source's rows are read from the data as it is now. revs: the data's revision
;; signals with the revision each had when rs was made or last caught up, (mcons signal revision).
;; data: a flat source's items, whose changes can be told; #f for a tree. arriving: signals of whether more may come.
;; codes: each row's key's hash code, once a key has been looked for.
(struct rows (n at [codes #:mutable] parent-of revs data arriving))
(define (rows-count rs) ((rows-n rs)))
(define (rows-ref rs i) ((rows-at rs) i))
(define (rows-parent-index rs i) ((rows-parent-of rs) i))
(define (rows-index rs key)
  (define codes (or (rows-codes rs) (let ([made (key-codes rs)]) (set-rows-codes! rs made) made)))
  (define code (equal-hash-code key))
  (for/first ([i (in-range (sub1 (fxvector-length codes)) -1 -1)]
              #:when (and (fx= (fxvector-ref codes i) code) (equal? key (source-row-key (rows-ref rs i)))))
    i))
;; Not a hash table of the keys (rally #313). Racket hashes only a part of a long string, so the paths of 20,000 files
;; in one folder have a few hundred codes between them, and a table spends 100 ms comparing them as it is filled. To
;; compute the codes takes 5 ms, and to look along them for the few keys a list asks for is quicker than a frame.
(define (key-codes rs)
  (define n (rows-count rs))
  (for/fxvector #:length n ([i (in-range n)]) (equal-hash-code (source-row-key (rows-ref rs i)))))
(define (rows-watch rs) (append (map mcar (rows-revs rs)) (rows-arriving rs)))
(define (rows-arriving? rs) (and (ormap signal-peek (rows-arriving rs)) #t))
(define (arriving xs) (let ([a (items-arriving xs)]) (if a (list a) '())))
(define (watching xs) (let ([rev (items-revision xs)]) (if rev (list (mcons rev (signal-peek rev))) '())))

(define (rows-changes! rs)
  (define behind (filter (lambda (w) (not (eqv? (signal-peek (mcar w)) (mcdr w)))) (rows-revs rs)))
  (cond
    [(null? behind) '()]
    [(not (rows-data rs)) 'reset]
    [else
     (define w (car behind))
     (define changes (items-changes-since (rows-data rs) (mcdr w)))
     (set-mcdr! w (signal-peek (mcar w)))
     (set-rows-codes! rs #f)
     (or changes 'reset)]))

(define (source-rows s expanded)
  (if (item-source-tree? s) (tree-rows s expanded) (flat-rows s)))

;; A flat source: row i is item i, made when asked, so a list of 100,000 costs nothing up front.
(define (flat-rows s)
  (define v (item-source-roots s))
  (rows (lambda () (items-count v))
        (lambda (i) (define it (items-ref v i)) (source-row it (source-key s it) 0 'leaf))
        #f
        (lambda (i) #f)
        (watching v)
        v
        (arriving v)))

;; A tree: one depth-first walk over the open branches, into a vector of rows and their parents.
(define (tree-rows s expanded)
  (define acc '()) (define parents '()) (define n 0)
  (define more '())
  (define watch '())   ; the roots and each open branch, where they say how they change
  (let walk ([xs (item-source-roots s)] [depth 0] [parent #f])
    (set! watch (append (watching xs) watch))
    (set! more (append (arriving xs) more))
    (for ([it (in-list (items->list xs))])
      (define k (source-key s it))
      (define open? (hash-ref expanded k #f))
      (define kind (cond [(not (source-has-children? s it)) 'leaf] [open? 'expanded] [else 'collapsed]))
      (define me n)
      (set! acc (cons (source-row it k depth kind) acc))
      (set! parents (cons parent parents))
      (set! n (add1 n))
      (when (eq? kind 'expanded) (walk ((item-source-children s) it) (add1 depth) me))))
  (define rv (list->vector (reverse acc)))
  (define pv (list->vector (reverse parents)))
  (rows (lambda () n) (lambda (i) (vector-ref rv i)) #f (lambda (i) (vector-ref pv i)) watch #f more))
