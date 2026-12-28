#lang racket/base
;; Item sources (layer 2; design §11, "one list view"): the data protocol that a list, a tree and,
;; later, a grid share. A source says what the items are and how they nest; it holds no view state.
;; The view keeps which items are open (`expanded`, keys) and asks for the rows that are showing,
;; which for a flat source is free and for a tree is one walk over the open branches. A change of the data
;; after that costs what changed, in a tree too: a stretch of its rows is put in, taken out, moved or made again.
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
;;   (rows-changes! rs) -> '() when rs is as the data is now; a list of items-change values, about rows, when
;;       the data changed in ways that can be told, after which rs is current again; 'reset when rs is to be
;;       made again (too much to tell)
;;   (rows-watch rs) -> the signals that change when the data under rs does: the same list (eq?) until a
;;       change brings or takes away an open branch
;;   (rows-count rs)  (rows-ref rs i) -> row  (rows-index rs key) -> index or #f
;;   (rows-parent-index rs i) -> index of row i's parent, or #f at the top level
;;   row: item key depth kind, kind 'leaf, 'collapsed or 'expanded
;;   (source-label src item)  (source-icon src item)  (source-key src item)  (source-tree? src)
;;   (source-enabled? src item)  (source-detail src item)  (source-separator? src item)
;;   (source-has-separators? src)
;;   (source-copy-cells src item cells?)   the item as text, a string for each column: its #:text alone, else its label and, with
;;                                         cells?, its cells
;;
;; Keys are compared with equal?, so a key may be a path, a string, a number.
(require (for-syntax racket/base racket/syntax) "../base/contract.rkt" racket/format racket/fixnum racket/treelist "items.rkt"
         (only-in "../tree/signal.rkt" signal? signal-peek))
(define item-fn/c (-> any/c any/c))
(define item-pred/c (-> any/c any/c))
(define ((always v) _) v)
(provide
 (struct-out source-row)
 (contract-out
  [item-source? (-> any/c boolean?)]
  [source-tree? (-> item-source? boolean?)]
  [source-has-separators? (-> item-source? boolean?)]
  [source-children (-> item-source? any/c list?)]
  [source-has-children? (-> item-source? any/c boolean?)]
  [source-copy-cells (-> item-source? any/c boolean? (listof string?))]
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

;; What a source tells of an item, one line each (rally #466): the keyword of both constructors and its contract, its default, and
;; the reader, (reader source item), with the contract of its answer. A reader answers what the procedure does, or with #:by what
;; the procedure given there makes of the source, that procedure (its default when none was given) and the item.
;;   (define-item-parts item-source list-source tree-source [name default given/c reader answer/c maybe-by] ...)
;; defines the struct, the two constructors and the readers. leaf?, which only a tree has, is #f for one whose items are leaves
;; when they have no children just now.
(define-syntax (define-item-parts stx)
  (syntax-case stx ()
    [(_ item-source list-source tree-source [name default given/c reader answer/c by ...] ...)
     (with-syntax ([item-source? (format-id #'item-source "~a?" #'item-source)]
                   [(keyword ...) (for/list ([n (in-list (syntax->list #'(name ...)))]) (string->keyword (symbol->string (syntax-e n))))]
                   [(get ...) (for/list ([n (in-list (syntax->list #'(name ...)))]) (format-id #'item-source "~a-~a" #'item-source n))]
                   [(answer ...) (for/list ([by (in-list (syntax->list #'((by ...) ...)))])
                                   (syntax-case by () [() #'(lambda (s f it) (f it))] [(#:by f) #'f]))])
       (with-syntax ([((option ...) ...) #'((keyword [name default]) ...)]
                     [((option/c ...) ...) #'((keyword given/c) ...)])
         #'(begin
             (provide (contract-out
                       [list-source (->* ((or/c list? items?)) (option/c ... ...) item-source?)]
                       [tree-source (->* ((or/c list? items?) (-> any/c (or/c list? items?)))
                                         (#:leaf? (or/c #f item-pred/c) option/c ... ...) item-source?)]
                       [reader (-> item-source? any/c answer/c)] ...))
             (struct item-source (roots children leaf? tree? name ...))
             (define (list-source items option ... ...)
               (item-source (as-items items) (always '()) (always #t) #f name ...))
             (define (tree-source roots children #:leaf? [leaf? #f] option ... ...)
               (item-source (as-items roots) children leaf? #t name ...))
             (define (reader s it) (answer s (get s) it)) ...)))]))
(define (yes? s f it) (and f (f it) #t))
;; What a program's own procedure gave, looked at where it comes in: a wrong one is named here, and not by whatever draws it.
(define ((string-of what none?) s f it)
  (define v (f it))
  (unless (or (string? v) (and none? (not v)))
    (raise-arguments-error 'item-source (format "~a did not give a string~a" what (if none? " or #f" "")) "item" it "it gave" v))
  v)
(define-item-parts item-source list-source tree-source
  [label ~a item-fn/c source-label string? #:by (string-of "#:label" #f)]
  [icon (always #f) item-fn/c source-icon any/c]
  [key values item-fn/c source-key any/c]
  [enabled? (always #t) item-pred/c source-enabled? boolean? #:by (lambda (s f it) (and (f it) (not (source-separator? s it))))]
  [detail (always #f) item-fn/c source-detail (or/c #f string?) #:by (string-of "#:detail" #t)]
  [separator? #f (or/c #f item-pred/c) source-separator? boolean? #:by yes?]
  [cells (always '()) (-> any/c (listof string?)) source-cells (listof string?)]
  [dimmed? (always #f) item-pred/c source-dimmed? boolean? #:by yes?]
  [checked? (always #f) (-> any/c (or/c #f 'off 'on)) source-checked (or/c #f 'off 'on)]
  [popup (always #f) (-> any/c (or/c #f 'closed 'open)) source-popup (or/c #f 'closed 'open)]
  [mnemonic (always #f) (-> any/c (or/c #f exact-nonnegative-integer?)) source-mnemonic (or/c #f exact-nonnegative-integer?)]
  [presents values item-fn/c source-presents any/c]
  [text #f (or/c #f (-> any/c string?)) source-text string? #:by (lambda (s f it) (if f (f it) (source-label s it)))])

(struct source-row (item key depth kind) #:transparent)

;; A list is copied into a vector once, so reading by position is fast; anything else is read where it is.
(define (as-items xs) (if (list? xs) (list->vector xs) xs))

(define (source-has-separators? s) (and (item-source-separator? s) #t))

(define (source-copy-cells s it cells?)
  (cons (source-text s it) (if (and cells? (not (item-source-text s))) (source-cells s it) '())))

(define (source-tree? s) (item-source-tree? s))
(define (source-roots s) (items->list (item-source-roots s)))
(define (source-children s it) (items->list ((item-source-children s) it)))
(define (source-has-children? s it)
  (define leaf? (item-source-leaf? s))
  (if leaf? (not (leaf? it)) (positive? (items-count ((item-source-children s) it)))))

;; The rows showing: how many, the row at an index, a row's parent, the signals to watch, what changed since that
;; was last asked, and the signals of whether more may come. Thunks, since the data is read as it is now.
;; codes: each row's key's hash code, once a key has been looked for.
(struct rows (n at parent-of watch* changes!* arriving [codes #:mutable #:auto]) #:auto-value #f)
(define (rows-count rs) ((rows-n rs)))
(define (rows-ref rs i) ((rows-at rs) i))
(define (rows-parent-index rs i) ((rows-parent-of rs) i))
(define (rows-index rs key)
  (or (and (not (rows-codes rs))        ; the row looked for after a search is most often the first
           (for/first ([i (in-range (min 16 (rows-count rs)))] #:when (equal? key (source-row-key (rows-ref rs i)))) i))
      (index-by-code rs key)))
(define (index-by-code rs key)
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
(define (rows-watch rs) ((rows-watch* rs)))
(define (rows-arriving? rs) (and (ormap signal-peek ((rows-arriving rs))) #t))
(define (rows-changes! rs)
  (define changes ((rows-changes!* rs)))
  (unless (null? changes) (set-rows-codes! rs #f))
  changes)
(define (arriving xs) (let ([a (items-arriving xs)]) (if a (list a) '())))
(define (watching xs) (let ([rev (items-revision xs)]) (if rev (list rev) '())))
(define (revision-now xs) (let ([rev (items-revision xs)]) (and rev (signal-peek rev))))

(define (source-rows s expanded)
  (if (item-source-tree? s) (tree-rows s expanded) (flat-rows s)))

;; A flat source: row i is item i, made when asked, so a list of 100,000 costs nothing up front.
;; (A flat source's index is the item's, so what its data tells is what its rows tell.)
(define (flat-rows s)
  (define v (item-source-roots s))
  (define seen (revision-now v))
  (define signals (append (watching v) (arriving v)))
  (rows (lambda () (items-count v))
        (lambda (i) (define it (items-ref v i)) (source-row it (source-key s it) 0 'leaf))
        (lambda (i) #f)
        (lambda () signals)
        (lambda ()
          (define now (revision-now v))
          (cond [(eqv? now seen) '()]
                [else (define changes (items-changes-since v seen))
                      (set! seen now)
                      (or changes 'reset)]))
        (lambda () (arriving v))))

;; ---- a tree's rows ------------------------------------------------------------------------------------------
;; One depth-first walk over the open branches makes the rows. Each is kept with the branch it is an item of, and
;; a branch knows its place among its parent's items and how many rows it has, so a change of a branch's items
;; is a change of a stretch of rows (rally #221): finding the stretch costs the open branches beside it and
;; beside those it is in, and a treelist splices it.

;; The roots, or an open item's children. at: the item's index in parent. seen: the items' revision the rows are
;; as of. subs: the open branches among its items, in no order. size: the rows under it, its subs' with them.
(struct branch (items parent depth [at #:mutable] [seen #:mutable] [subs #:mutable] [size #:mutable] [live? #:mutable]))
(struct entry (row branch))
(define gone (string->uninterned-symbol "gone"))   ; for an item put in and, later in the same changes, taken out

(define (branch-offset b i)      ; how far below b's first row its item i is
  (for/fold ([n i]) ([sub (in-list (branch-subs b))] #:when (< (branch-at sub) i)) (+ n (branch-size sub))))
(define (branch-row b i)         ; the row of b's item i
  (define parent (branch-parent b))
  (+ (branch-offset b i) (if parent (add1 (branch-row parent (branch-at b))) 0)))
(define (branch-grow! b by)
  (when b (set-branch-size! b (+ (branch-size b) by)) (branch-grow! (branch-parent b) by)))
(define (branch-drop! b)         ; b and what is open under it are no longer shown
  (set-branch-live?! b #f)
  (for-each branch-drop! (branch-subs b)))
(define (branch-behind? b) (not (eqv? (revision-now (branch-items b)) (branch-seen b))))

(define (tree-rows s expanded)
  (define shown (treelist))      ; of entries
  (define branches '())          ; every open one, and those dropped since they were last sorted out
  (define signals '())           ; what to watch
  (define current? #t)           ; #f once the rows can't be brought up to date: they are to be made again

  ;; it as a row, and its children when they show. One that is open and has none is watched all the same,
  ;; since it may get some; not where leaf? answers, which is there so that children need not be made.
  (define (row-of it depth)
    (define key (source-key s it))
    (define leaf? (item-source-leaf? s))
    (define children
      (and (hash-ref expanded key #f) (not (and leaf? (leaf? it))) (as-items ((item-source-children s) it))))
    (define kind
      (cond [children (if (or leaf? (positive? (items-count children))) 'expanded 'leaf)]
            [(source-has-children? s it) 'collapsed]
            [else 'leaf]))
    (values (source-row it key depth kind) children))

  ;; The entries of b's items its, the first of them at from, put in front of acc last first; and the branches
  ;; that are open among them, which b is not told of.
  (define (walk b its from acc)
    (for/fold ([acc acc] [subs '()]) ([it (in-list its)] [i (in-naturals from)])
      (cond
        [(eq? it gone) (values (cons (entry (source-row #f gone (branch-depth b) 'leaf) b) acc) subs)]
        [else
         (define-values (row children) (row-of it (branch-depth b)))
         (define with-row (cons (entry row b) acc))
         (cond [children (define-values (sub with-sub) (open children b i with-row))
                         (values with-sub (cons sub subs))]
               [else (values with-row subs)])])))
  (define (open items parent at acc)
    (define b (branch items parent (if parent (add1 (branch-depth parent)) 0) at (revision-now items) '() 0 #t))
    (define its (items->list items))
    (define-values (entries subs) (walk b its 0 acc))
    (set-branch-subs! b subs)
    (set-branch-size! b (for/fold ([n (length its)]) ([sub (in-list subs)]) (+ n (branch-size sub))))
    (set! branches (cons b branches))
    (values b entries))

  (define (splice! at n new)     ; the entries new, a treelist, in place of the n at at
    (set! shown (treelist-append (treelist-take shown at) new (treelist-drop shown (+ at n)))))
  (define (set-row! i row) (set! shown (treelist-set shown i (entry row (entry-branch (treelist-ref shown i))))))
  (define (row-at i) (entry-row (treelist-ref shown i)))

  ;; What is told, newest first: changes of nothing left out, and updates that follow on made one.
  (define (tell kind at n to told)
    (define before (and (pair? told) (car told)))
    (cond
      [(or (zero? n) (eqv? at to)) told]
      [(and before (eq? kind 'update) (eq? (items-change-kind before) 'update)
            (= at (+ (items-change-at before) (items-change-count before))))
       (cons (items-change 'update (items-change-at before) (+ (items-change-count before) n) #f) (cdr told))]
      [else (cons (items-change kind at n to) told)]))

  ;; b's items changed by c, and then by later; they are read as they are after all of those.
  (define (apply-change! b c later told)
    (define at (items-change-at c)) (define n (items-change-count c))
    (define (item-at-last i)
      (define last-i (for/fold ([i i]) ([c (in-list later)]) (and i (items-index-after i c))))
      (if last-i (items-ref (branch-items b) last-i) gone))
    (define (renumber-subs!)     ; where c takes them; those it takes out are dropped
      (set-branch-subs! b (for*/list ([sub (in-list (branch-subs b))]
                                      [to (in-value (items-index-after (branch-at sub) c))]
                                      #:when (or to (begin (branch-drop! sub) #f)))
                            (set-branch-at! sub to)
                            sub)))
    (define row (branch-row b at))
    (case (items-change-kind c)
      [(insert)
       (define-values (entries subs) (walk b (for/list ([i (in-range at (+ at n))]) (item-at-last i)) at '()))
       (define new (list->treelist (reverse entries)))
       (renumber-subs!)
       (set-branch-subs! b (append subs (branch-subs b)))
       (splice! row 0 new)
       (branch-grow! b (treelist-length new))
       (tell 'insert row (treelist-length new) #f told)]
      [(remove)
       (define len (- (branch-row b (+ at n)) row))
       (renumber-subs!)
       (splice! row len (treelist))
       (branch-grow! b (- len))
       (tell 'remove row len #f told)]
      [(move)
       (define len (- (branch-row b (+ at n)) row))
       (define moved (treelist-sublist shown row (+ row len)))
       (renumber-subs!)          ; the moved ones are at (items-change-to c) or after, so are not counted before it
       (define to (branch-row b (items-change-to c)))
       (splice! row len (treelist))
       (splice! to 0 moved)
       (tell 'move row len to told)]
      [else
       (for/fold ([told told]) ([i (in-range at (+ at n))])
         (define it (item-at-last i))
         (if (eq? it gone) told (update-item! b i it told)))]))

  ;; b's item i is now it, or changed inside. What is open under it stays as it is when its children are the same
  ;; items and say how they change; otherwise they are read again, and what is told is where they differ.
  (define (update-item! b i it told)
    (define at (branch-row b i))
    (define old (for/first ([sub (in-list (branch-subs b))] #:when (= (branch-at sub) i)) sub))
    (define-values (row children) (row-of it (branch-depth b)))
    (cond
      [(if old
           (and children (eq? children (branch-items old)) (items-revision children))
           (not children))
       (set-row! at row)
       (tell 'update at 1 #f told)]
      [else
       (define-values (sub entries) (if children (open children b i '()) (values #f '())))
       (define new (list->treelist (reverse entries)))
       (define len (if old (branch-size old) 0))
       (define was (treelist-sublist shown (add1 at) (+ at 1 len)))
       (when old (branch-drop! old))
       (set-branch-subs! b (let ([others (remq old (branch-subs b))]) (if sub (cons sub others) others)))
       (set-row! at row)
       (splice! (add1 at) len new)
       (define len* (treelist-length new))
       (branch-grow! b (- len* len))
       (define shorter (min len len*))
       (define (same? i j)
         (define a (entry-row (treelist-ref was i))) (define b (entry-row (treelist-ref new j)))
         (and (= (source-row-depth a) (source-row-depth b)) (equal? (source-row-key a) (source-row-key b))))
       (define head (let loop ([n 0]) (if (and (< n shorter) (same? n n)) (loop (add1 n)) n)))
       (define tail
         (let loop ([n 0]) (if (and (< n (- shorter head)) (same? (- len n 1) (- len* n 1))) (loop (add1 n)) n)))
       (define from (+ at 1 head))
       (define in (- len* head tail))
       (tell 'update (+ from in) tail #f
             (tell 'insert from in #f
                   (tell 'remove from (- len head tail) #f
                         (tell 'update at (add1 head) #f told))))]))

  ;; After b's items changed, the item b is under may have got its first child or lost its last.
  (define (update-owner! b told)
    (cond
      [(branch-parent b)
       (define at (branch-row (branch-parent b) (branch-at b)))
       (define row (row-at at))
       (define kind (if (source-has-children? s (source-row-item row)) 'expanded 'leaf))
       (cond [(eq? kind (source-row-kind row)) told]
             [else (set-row! at (struct-copy source-row row [kind kind]))
                   (tell 'update at 1 #f told)])]
      [else told]))

  (define (sort-out-branches!)
    (set! branches (filter branch-live? branches))
    (define now
      (append (append-map* watching branches) (append-map* arriving branches)))
    (unless (and (= (length now) (length signals)) (andmap eq? now signals)) (set! signals now)))
  (define (append-map* f bs) (for*/list ([b (in-list bs)] [x (in-list (f (branch-items b)))]) x))

  ;; The application's procedures run in here and may raise part of the way through: then the rows are neither
  ;; the old nor the new, and current? stays #f.
  (define (catch-up!)
    (define behind (if current? (filter branch-behind? branches) '()))
    (cond
      [(not current?) 'reset]
      [(null? behind) '()]
      [else
       (set! current? #f)
       (let next ([bs behind] [told '()])
         (cond
           [(null? bs) (sort-out-branches!) (set! current? #t) (reverse told)]
           [(not (branch-live? (car bs))) (next (cdr bs) told)]    ; a change before took it out
           [else
            (define b (car bs))
            (define changes (items-changes-since (branch-items b) (branch-seen b)))
            (set-branch-seen! b (revision-now (branch-items b)))
            (if changes
                (next (cdr bs)
                      (update-owner! b
                                     (let loop ([cs changes] [told told])
                                       (if (null? cs) told (loop (cdr cs) (apply-change! b (car cs) (cdr cs) told))))))
                'reset)]))]))

  (define-values (_ entries) (open (item-source-roots s) #f 0 '()))
  (set! shown (list->treelist (reverse entries)))
  (sort-out-branches!)
  (rows (lambda () (treelist-length shown))
        row-at
        (lambda (i)
          (define b (entry-branch (treelist-ref shown i)))
          (and (branch-parent b) (branch-row (branch-parent b) (branch-at b))))
        (lambda () signals)
        catch-up!
        (lambda () (append-map* arriving branches))))
