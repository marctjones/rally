#lang racket/base
;; How high a long text is, all of it, and where in it a height is (layer 2; docs/DESIGN.md section 11, C2, "Heights"; rally #467). A flow
;; (text-flow.rkt) lays out the rows that it is asked for; this keeps how high each block came out, in an index
;; (block-index.rkt), and goes from one flow to the next, the text after an edit for one, with all that the edit did not touch.
;; What was never laid out has a height that is guessed, from the number of lines and characters.
;;
;;   (make-flow-heights f)            those of a flow of which nothing is known yet
;;   (flow-heights-next h f [change]) those for f, the flow that comes after h's. change: what led from the one's text to the other's,
;;                                    a change set, where that is known
;;   (heights-total h)                how high all of it is
;;   (heights-row-top h r)            how far below the text's top a row of the flow starts
;;   (heights-row-at h y)             -> the row that far down, and how far below its top
;;   (heights-note! h r)              a row that was laid out: its block is known now
;;   (heights-measure! h enough?)     lays out what is not known yet, from the top, until enough? says yes; -> whether all is known
;;   (heights-known? h)               whether all is
;;   (heights-known-in? h from to)    whether all is of what has some of from..to, before anything more is laid out for the asking
;;   (heights-know! h f from to)      lays that out, by f: the flow of h, or one like it (flow-afresh)
;;   (heights-down! h f pos y)        -> the row that is y, from 0, below the top of the block at pos, a block's start, and how far below its own
;;                                    top that is, once all between is laid out; #f and what is left of y when the text ends before
;;   (heights-apart h f a b)          how far below the top of row a, of f as there, the top of row b is, once all between is known
;;   (flow-heights-change h)          for those that came by flow-heights-next, the change set they came by, else #f
;;
;; What is known is what laying the whole text out afresh would give, with one exception. A source of decorations that is a procedure
;; can't be asked what it says now of text far away. While a program gives the same procedure, or one that Rally made of the same values, its
;; answers are taken to be the same for lines that did not change; and wherever rows are laid out, heights-note! puts right what is not
;; so. Another procedure makes every height a guess, to be measured again.
(require "../base/contract.rkt" racket/list "text-flow.rkt" "block-index.rkt" "layout.rkt" "../base/text-lib.rkt" "../base/rich-text.rkt" "../tree/text-decoration.rkt"
         "../drawing/text-style.rkt" "../drawing/theme.rkt")
(provide
 (contract-out
  [flow-heights? (-> any/c boolean?)]
  [flow-heights-flow (-> flow-heights? text-flow?)]
  [make-flow-heights (-> text-flow? flow-heights?)]
  [flow-heights-next (->* (flow-heights? text-flow?) (changes?) flow-heights?)]
  [heights-total (-> flow-heights? (>=/c 0))]
  [heights-row-top (-> flow-heights? flow-row? (>=/c 0))]
  [heights-row-at (-> flow-heights? real? (values flow-row? (>=/c 0)))]
  [heights-note! (-> flow-heights? flow-row? any)]
  [heights-measure! (-> flow-heights? (-> any/c) boolean?)]
  [heights-known? (-> flow-heights? boolean?)]
  [heights-known-in? (-> flow-heights? exact-nonnegative-integer? exact-nonnegative-integer? boolean?)]
  [heights-know! (-> flow-heights? text-flow? exact-nonnegative-integer? exact-nonnegative-integer? any)]
  [heights-down! (-> flow-heights? text-flow? exact-nonnegative-integer? (>=/c 0) (values (or/c #f flow-row?) (>=/c 0)))]
  [heights-apart (-> flow-heights? text-flow? flow-row? flow-row? real?)]
  [flow-heights-change (-> flow-heights? (or/c #f changes?))]
  ;; for tests
  [flow-heights-index (-> flow-heights? any/c)]
  [flow-heights-age (-> flow-heights? exact-nonnegative-integer?)]))

;; index: replaced as more becomes known. age: of the blocks that hold for this flow. changed: places in what the last edits
;; changed, which is laid out when a height is next asked for.
(struct flow-heights (flow [index #:mutable] age [changed #:mutable] change))
(define (text-of h) (text-flow-text (flow-heights-flow h)))
;; The text's end counts as a character, so that the last block has one when its line is empty.
(define (places-in f) (add1 (rope-length (text-flow-text f))))
;; A text of a few paragraphs is measured as soon as a height is asked for (settle!).
(define (make-flow-heights f) (flow-heights f (index-of-gap (places-in f)) 0 '(0) #f))

;; ---- measuring --------------------------------------------------------------------------------------

;; How many lines start before a place; one more than there are breaks for the place after the text.
(define (lines-before t pos) (if (> pos (rope-length t)) (rope-line-count t) (sub1 (rope-offset->line t pos))))
(define (measure b t age)
  (measured (- (flow-block-end b) (flow-block-start b)) (- (lines-before t (flow-block-end b)) (lines-before t (flow-block-start b)))
            (flow-block-rows b) (inexact->exact (flow-block-height b)) (flow-block-joined? b) (flow-block-shape b) (flow-block-sized b) (flow-block-boxed? b) (flow-block-reached b) age))
;; The block that starts at pos, when it is known.
(define (known-at h pos)
  (define-values (p before) (index-at (flow-heights-index h) pos))
  (and (measured? p) (= (sums-chars before) pos) (= (measured-age p) (flow-heights-age h)) p))

;; Lays out from the block that has pos on by f, the flow of h or one like it, until what follows is known, or enough? says yes after a block.
(define (measure-on! h f pos enough?)
  (define t (text-of h))
  (define first-block (flow-block-at f pos))
  (let loop ([b first-block] [out '()])
    (define all (cons (measure b t (flow-heights-age h)) out))
    (define end (flow-block-end b))
    (if (or (enough?) (>= end (places-in f)) (known-at h end))
        (set-flow-heights-index! h (index-splice (flow-heights-index h) (flow-block-start first-block) end (reverse all)))
        (loop (flow-block-after f b) all))))

(define (heights-note! h r)
  (define f (flow-heights-flow h))
  (define-values (start _y) (flow-row-in-block f r))
  (define b (flow-block-at f start))
  (define m (measure b (text-of h) (flow-heights-age h)))
  (define-values (p before) (index-at (flow-heights-index h) start))
  (unless (and (measured? p) (= (sums-chars before) start) (= (measured-age p) (measured-age m)) (= (measured-chars p) (measured-chars m))
               (= (measured-height p) (measured-height m)) (= (measured-rows p) (measured-rows m)))
    (set-flow-heights-index! h (index-splice (flow-heights-index h) start (flow-block-end b) (list m)))))

(define (heights-known? h)
  (settle! h)
  (not (index-first-unsure (flow-heights-index h) 0 (flow-heights-age h))))
(define (heights-measure! h enough?)
  ;; by a flow of its own, so that what is laid out here only to be measured is not kept
  (define f (flow-afresh (flow-heights-flow h)))
  (let loop ()
    (define at (index-first-unsure (flow-heights-index h) 0 (flow-heights-age h)))
    (cond [(not at) #t]
          [(enough?) #f]
          [else (measure-on! h f at enough?) (loop)])))

;; Where the first block starts from pos on, before to, that is not known; #f for none.
(define (unsure-in h pos to)
  (define at (index-first-unsure (flow-heights-index h) pos (flow-heights-age h)))
  (and at (< at to) at))
(define (heights-known-in? h from to) (not (unsure-in h from to)))
(define (heights-know! h f from to)
  (define at (unsure-in h from to))
  (when at (measure-on! h f (max from at) (lambda () #t)) (heights-know! h f from to)))
(define (heights-down! h f pos y)
  (define (top at) (let-values ([(_p before) (index-at (flow-heights-index h) at)]) (sums-height before)))   ; from what is known alone
  (define end (places-in f))
  (let loop ()
    (define at (unsure-in h pos end))
    (define start (top pos))
    (cond
      [(and at (<= (- (top at) start) y)) (measure-on! h f (max pos at) (lambda () #t)) (loop)]
      [else
       (define all (- (sums-height (index-sums (flow-heights-index h))) start))
       (cond
         [(and (not at) (>= y all)) (values #f (- y all))]
         [else
          (define-values (_p before) (index-find (flow-heights-index h) (lambda (s) (> (- (sums-height s) start) y))))
          (flow-block-row f (sums-chars before) (- y (- (sums-height before) start)))])])))

(define (heights-apart h f a b)
  (define (top r)
    (define-values (start y) (flow-row-in-block f r))
    (define-values (_p before) (index-at (flow-heights-index h) start))
    (+ (sums-height before) y))
  (- (top b) (top a)))

;; What an edit changed is mostly in view, and laid out for that already. More than a few paragraphs wait for heights-measure!.
(define at-once 5000)
(define (settle! h)
  (define changed (flow-heights-changed h))
  (unless (null? changed)
    (set-flow-heights-changed! h '())
    (for ([pos (in-list changed)])
      (define-values (p before) (index-at (flow-heights-index h) pos))
      (when (and (gap? p) (<= (gap-chars p) at-once)) (measure-on! h (flow-heights-flow h) (sums-chars before) (lambda () #f))))))

;; ---- asking -----------------------------------------------------------------------------------------

;; How high what these sums are of is: the sums from the text's start up to a block's edge.
(define ((height-by h) s)
  (define all (index-sums (flow-heights-index h)))
  (define f (flow-heights-flow h))
  (define (guess lines characters) (flow-guess f lines characters))
  ;; what was laid out says how much higher than a guess this text's lines are, with its headings and the space between its paragraphs
  (define known (guess (sums-breaks all) (- (sums-chars all) (sums-gap-chars all))))
  (define scale (if (> (sums-rows all) 20) (/ (sums-height all) (max 1 known)) 1))
  (cond [(= 0 (sums-gap-chars s)) (sums-height s)]
        [else (+ (sums-height s)
                 (* scale (guess (max 0 (- (lines-before (text-of h) (sums-chars s)) (sums-breaks s))) (sums-gap-chars s))))]))

(define (heights-total h) (settle! h) ((height-by h) (index-sums (flow-heights-index h))))
(define (heights-row-top h r)
  (settle! h)
  (heights-note! h r)
  (define-values (start y) (flow-row-in-block (flow-heights-flow h) r))
  (define-values (_p before) (index-at (flow-heights-index h) start))
  (+ ((height-by h) before) y))
(define (heights-row-at h y)
  (settle! h)
  (define f (flow-heights-flow h))
  (define height (height-by h))
  (define-values (p before) (index-find (flow-heights-index h) (lambda (s) (> (height s) y))))
  (define start (sums-chars before))
  (define down (max 0 (- y (height before))))
  (cond
    [(measured? p) (flow-block-row f start down)]
    [else
     (define high (max 1 (- (height (sums-add before (sums (gap-chars p) 0 0 0 (gap-chars p)))) (height before))))
     (values (flow-row-at f (+ start (min (sub1 (gap-chars p)) (exact-floor* (* (gap-chars p) (/ down high)))))) 0)]))
(define (exact-floor* x) (inexact->exact (floor x)))

;; ---- from one flow to the next ------------------------------------------------------------------------

(define (flow-heights-next h f [change #f])
  (define old (flow-heights-flow h))
  (define old-text (text-flow-text old)) (define new-text (text-flow-text f))
  (define c (if (and change (= (changes-length change) (rope-length old-text)) (= (changes-new-length change) (rope-length new-text)))
                change
                (changes-between old-text new-text)))
  (define age (if (and (flow-measures-as? old f) (same-procedures? old f)) (flow-heights-age h) (add1 (flow-heights-age h))))
  (define-values (index places) (text-changed (flow-heights-index h) (changes-ranges c)))
  (define-values (index* places*)
    (for/fold ([ix index] [places places]) ([span (in-list (append (said-otherwise old f c) (sized-otherwise index f) (flow-widths-otherwise old f c) (flow-floats-otherwise old f c)))])
      (define end (sub1 (places-in f)))
      (define-values (from to) (touched ix (min (car span) end) (min (cdr span) end)))
      (values (index-splice ix from to (list (gap (- to from)))) (cons from places))))
  (define places-now (remove-duplicates places*))
  (define carried (for/list ([p (in-list (flow-heights-changed h))]) (changes-map-pos c (min p (rope-length old-text)))))
  (flow-heights f (for/fold ([ix index*]) ([p (in-list places-now)]) (reached-checked (tables-checked ix f p) f p)) age
                  (let ([all (remove-duplicates (append places-now carried))]) (if (> (length all) 50) (take all 50) all))
                c))

;; The index with a gap for all that touches a range that was replaced, and a place in each gap. ranges: (list from to size).
;; What an earlier range touches can reach into the gap of a later one: the two become one gap, with one place (#616).
(define (text-changed ix ranges)
  (for/fold ([ix ix] [places '()]) ([r (in-list (reverse ranges))])     ; the last first, so that the places of the others hold
    (define-values (a b) (values (first r) (second r)))
    (define more (- (third r) (- b a)))
    (define-values (from to) (touched ix a b))
    (values (index-splice ix from to (list (gap (+ (- to from) more)))) (cons from (for/list ([p (in-list places)] #:when (>= p to)) (+ p more))))))

;; The blocks to lay out again for a change of a..b. Beside a table's row also the one before or after it: a fold that has a part of a table
;; hides only what is outside it, so what a paragraph beside it shows goes by where the table ends. A gap may have such a row in it.
(define (touched ix a b)
  (define-values (from to) (index-touched ix a b))
  (define-values (first-part first-before) (index-at ix from))
  (define-values (last-part last-before) (index-at ix (max from (sub1 to))))
  (define (beside? p) (or (gap? p) (measured-shape p)))
  (define-values (a* b*)
    (values (if (beside? first-part) (block-before ix (sums-chars first-before)) from)
            (if (beside? last-part) (block-after ix (+ (sums-chars last-before) (part-chars last-part))) to)))
  ;; a paragraph's box ends or goes on with the one beside it
  (define (boxed-at? pos) (let-values ([(p _before) (index-at ix pos)]) (and (measured? p) (measured-boxed? p))))
  (values (if (and (> a* 0) (boxed-at? (sub1 a*))) (block-before ix a*) a*)
          (if (and (< b* (sums-chars (index-sums ix))) (boxed-at? b*)) (block-after ix b*) b*)))
(define (part-chars p) (if (gap? p) (gap-chars p) (measured-chars p)))
;; A block's edge moved over the one before it, or after it, and those joined to that.
(define (block-before ix edge) (if (= edge 0) 0 (let-values ([(from _to) (index-touched ix (sub1 edge) (sub1 edge))]) from)))
(define (block-after ix edge)
  (if (= edge (sums-chars (index-sums ix))) edge (let-values ([(_from to) (index-touched ix (add1 edge) (add1 edge))]) to)))

;; Where the decorations or the properties say something else than before, of what a height depends on.
(define (said-otherwise old f c)
  (define theme (text-flow-theme f))
  (define (key d) (decoration-height-key d theme))
  (define (sets g) (filter decoration-set? (text-flow-sources g)))
  (define-values (before after) (values (sets old) (sets f)))
  (define n (max (length before) (length after)))
  (define (filled l) (append l (for/list ([_ (in-range (- n (length l)))]) empty-decoration-set)))
  (define (rich g) (rich-text (text-flow-text g) (text-flow-properties g)))
  (append (if (list-items-moved? (rich old) (rich f) c) '() (list-item-differences (list-items (rich old)) (list-items (rich f)) c))
          (property-set-differences (property-set-map (text-flow-properties old) c) (text-flow-properties f)
                                    (lambda (kv) (and (not (memq (car kv) '(link underline strike fill))) kv)))
          (append* (for/list ([a (in-list (filled before))] [b (in-list (filled after))])
                     (decoration-set-differences (decoration-set-map a c) b key)))))
;; What of a decoration can make rows higher or lower, or #f.
(define (decoration-height-key d theme)
  (define spec (decoration-spec d))
  (define (wide? style) (style-measures? style theme))
  (case (decoration-kind d)
    [(mark) (and (styled? spec) (wide? (styled-style spec)) spec)]
    [(replace) (list 'replace spec)]
    [(widget) (and (shown-as? spec) (list 'widget spec (decoration-side d)))]
    [(line) (and (line-look? spec)
                 (let ([key (list (line-look-prefix spec) (line-look-wrap-prefix spec) (and (wide? (line-look-style spec)) (line-look-style spec))
                                  (line-look-space-before spec) (line-look-space-after spec) (line-look-indent-start spec) (line-look-indent-end spec)
                                  (line-look-line-spacing spec) (line-look-tab-stops spec) (line-look-borders spec) (line-look-background spec)
                                  (and (string? (line-look-prefix spec)) (wide? (line-look-prefix-style spec)) (line-look-prefix-style spec)))])
                   (and (not (equal? key '(0 0 #f 0 0 0 0 #f () #f #f #f))) key)))]
    [else #f]))
(define (style-measures? s theme)
  (define style (if (symbol? s) (theme-text-style theme s) s))
  (and style (or (text-style-weight style) (text-style-slant style) (text-style-family style) (text-style-size style)) #t))

;; Whether the sources that are procedures say what those of the flow before did, of lines that did not change.
(define (same-procedures? old f)
  (define (those g)
    (for*/list ([s (in-list (text-flow-sources g))] #:unless (decoration-set? s)
                [key (in-value (decoration-source-key s))]
                ;; not one of the flow's own properties, which said-otherwise compares, nor one that changes no height
                #:unless (and key (case (car key)
                                    [(properties) (eq? (cdr key) (text-flow-properties g))]
                                    [else (not (style-measures? (cadr key) (text-flow-theme g)))])))
      (or key s)))
  (define-values (a b) (values (those old) (those f)))
  (and (= (length a) (length b))
       (andmap (lambda (x y) (or (eq? x y) (and (pair? x) (pair? y) (eq? (car x) (car y) 'text) (equal? (cdr x) (cdr y))))) a b)))

;; Where an element in the text has another size than its block was laid out with.
(define (sized-otherwise ix f)
  (for/list ([at+block (in-list (index-sized ix))]
             #:when (for/or ([v+size (in-list (measured-sized (cdr at+block)))]) (not (equal? (cdr v+size) (flow-view-size f (car v+size))))))
    (cons (car at+block) (car at+block))))

;; The blocks after the gap at pos go into it for as long as something else that stands beside the text reaches them than did, or no longer does (rally #537), each with those joined
;; to it: where a line is cut for its room to change goes by what is above.
(define (reached-checked ix f pos)
  (define-values (p before) (index-at ix pos))
  (define from (sums-chars before))
  (define to (+ from (if (gap? p) (gap-chars p) 0)))
  (define-values (next _next-before) (if (and (gap? p) (< to (places-in f))) (index-at ix to) (values #f #f)))
  (define (outdated? next)
    (and (measured? next) (or (pair? (measured-reached next)) (text-flow-floats f)) (not (equal? (measured-reached next) (flow-reached f to)))))
  (cond
    [(and next (outdated? next))
     (define end (block-after ix to))
     (reached-checked (index-splice ix from end (list (gap (- end from)))) f pos)]
    [else ix]))

;; A table's rows depend on more than their own text: on where the columns are, on being the last, and through merged cells on one
;; another. The gap at pos made as wide as that takes, in the text as it is now.
(define (tables-checked ix f pos)
  (define-values (p before) (index-at ix pos))
  (define from (sums-chars before)) (define to (+ from (if (gap? p) (gap-chars p) 0)))
  ;; the table's row that ends or starts where the gap does, as it was laid out, and where it starts
  (define (row-with pos) (let-values ([(q before) (index-at ix pos)]) (values (and (measured? q) (measured-shape q) q) (sums-chars before))))
  (define-values (next next-at) (if (< to (places-in f)) (row-with to) (values #f #f)))
  (define-values (above above-at) (if (> from 0) (row-with (sub1 from)) (values #f #f)))
  (define (widened a b) (tables-checked (index-splice ix a b (list (gap (- b a)))) f a))
  ;; what has to go beside the gap: 'table, all with the same columns; 'row, that one; or #f
  (define (outdated q at joined?)
    (define now (flow-table-row-at f at))
    (cond [(not (and now (equal? (flow-shape-columns (flow-table-row-shape now)) (columns-of q)))) 'table]
          [(or (joined? (flow-table-row-shape now)) (not (= (flow-table-row-start now) at)) (not (= (- (flow-table-row-end now) at) (measured-chars q)))
               (not (equal? (flow-table-row-shape now) (measured-shape q))))
           'row]
          [else #f]))
  (cond
    [(not (gap? p)) ix]
    [(and next (outdated next next-at flow-shape-above?))
     => (lambda (what) (widened from (if (eq? what 'table) (block-after ix (end-of-table ix to (columns-of next))) (+ to (measured-chars next)))))]
    [(and above (outdated above above-at flow-shape-below?))
     => (lambda (what) (widened (if (eq? what 'table) (block-before ix (start-of-table ix from (columns-of above))) above-at) to))]
    [else ix]))
(define (columns-of p) (and (measured? p) (measured-shape p) (flow-shape-columns (measured-shape p))))
;; How far the rows with these columns go on from a place, and how far back.
(define (end-of-table ix at columns)
  (define-values (p before) (index-at ix at))
  (if (and (= (sums-chars before) at) (equal? (columns-of p) columns)) (end-of-table ix (+ at (measured-chars p)) columns) at))
(define (start-of-table ix at columns)
  (define-values (p before) (if (> at 0) (index-at ix (sub1 at)) (values #f #f)))
  (if (equal? (columns-of p) columns) (start-of-table ix (sums-chars before) columns) at))
