#lang racket/base
;; Layout (layer 2; design §6, "Layout: constraints down, sizes up"). A parent passes box constraints
;; to layout-child!, gets a size back, and places the child with place-child!. One pass, one hook per
;; panel. A separate, cached, side-effect-free intrinsic query serves the few cases that need a
;; natural size before constraints (auto grid tracks, a leaf's own size).
;;
;;   (layout-child! el constraints) -> size     cached while el is clean and constraints is the same
;;   (size-under el constraints) -> size or #f   the size that layout-child! would answer, with nothing laid out or moved
;;                                     for it; #f: that can't be told, lay it out (what is asked costs as little as a layout that is cached)
;;   (place-child! el x y)             x, y in the parent's coordinates; edges rounded, not sizes
;;   (relayout! el) -> boolean         a relayout boundary laid out again in place (root/frame.rkt)
;;   (intrinsic-size el) -> size       cached until el's size may have changed
;;   (min-content-width el) -> w or #f  how narrow el can be, when it can be narrower than that
;;   (overflowing-elements [el])       of every tree, or of el and what is in it: each with the children its layout put past its edge
;;
;; Height for a width is what layout-child! answers under a bounded width. A parent that would hand
;; out more than it has (a row whose children do not fit, a grid's auto columns) takes width back from
;; the children that have a minimum, so that they wrap (rally #216, #217).
;;
;; The panels: stack (a row or a column, gaps not margins, children stretch across by default and
;; share leftover space by their `grow`), wrap-row (a row that goes on in a new line when a child does
;; not fit), and grid (pixel, auto and fractional tracks; children name
;; their cell with the attached grid-row, grid-column, row-span and column-span). Start and end, not
;; left and right: a horizontal stack runs right to left under direction 'rtl.
(require "../base/contract.rkt" racket/list racket/math "../base/geom.rkt" "../tree/property.rkt" "../tree/element.rkt" (only-in "../tree/invoker.rkt" unbroken))
(provide row column stack stack-type wrap-row wrap-row-type grid grid-type auto
         (contract-out
          [layout-child! (-> element? constraints? size?)]
          [size-under (-> element? constraints? (or/c #f size?))]
          [layouts-run (-> exact-nonnegative-integer?)]
          ;; pairs of an element and a list of elements, which the contract does not go through: a frame asks for each element
          ;; that moves, and there may be as many past the edge (rally #448)
          [overflowing-elements (->* () ((or/c #f element?)) list?)]
          [place-child! (-> element? real? real? any)]
          [relayout! (-> element? boolean?)]
          [intrinsic-size (-> element? size?)]
          [natural-size (-> element? size?)]
          [min-content-width (-> element? (or/c #f (>=/c 0)))]
          [in-flow-children (-> element? (listof element?))]
          [row? (-> any/c boolean?)]
          [column? (-> any/c boolean?)]
          [stack? (-> any/c boolean?)]
          [grid? (-> any/c boolean?)]
          [wrap-row? (-> any/c boolean?)]
          [fr (-> (and/c real? positive?) fr?)]
          [fr? (-> any/c boolean?)]
          [fr-weight (-> fr? (and/c real? positive?))]
          [px (-> (and/c real? (not/c negative?)) real?)]))

;; The element's own size limits (width, height, min-, max-) applied to the parent's constraints.
(define (own-constraints el c)
  (define w (property el 'width)) (define h (property el 'height))
  (define (clamp lo hi v) (max lo (min hi v)))
  (define min-w (clamp (constraints-min-w c) (constraints-max-w c) (max (property el 'min-width) (or w 0))))
  (define max-w (clamp min-w (constraints-max-w c) (min (property el 'max-width) (or w +inf.0))))
  (define min-h (clamp (constraints-min-h c) (constraints-max-h c) (max (property el 'min-height) (or h 0))))
  (define max-h (clamp min-h (constraints-max-h c) (min (property el 'max-height) (or h +inf.0))))
  (constraints min-w max-w min-h max-h))

;; How many layout hooks have run in this program, for a tool that asks what a frame did.
(define layouts 0)
(define (layouts-run) layouts)

(define (layout-child! el c)
  (cond
    [asking (answer-size el c)]
    [(not (element-visible? el)) (set-element-size! el (size 0 0)) (set-element-boundary?! el #f) (size 0 0)]
    [(laid-out-under? el c) (element-size el)]
    [else
     (unbroken
      (define c* (own-constraints el c))
      ;; a relayout boundary (design §6): its size cannot follow its content. An element its parent
      ;; first measured under loose constraints and then held tight (a grid's auto row) is none: the
      ;; tight size came from its content. 'measured says so until the parent's next layout
      (define tight? (or (let ([says (element-type-relayout-boundary? (element-type el))]) (if (procedure? says) (says el) says)) (constraints-tight? c*)))
      (set-element-boundary?! el (cond [(not tight?) 'measured]
                                       [(eq? (element-boundary? el) 'measured) 'measured]
                                       [else #t]))
      ;; one that is now held tight at what was measured passes that on: what it holds was measured in that same layout, and the tight
      ;; sizes it gives them come from their content too
      (unless (and tight? (eq? (element-boundary? el) 'measured))
        (for ([k (in-list (element-children el))])
          (when (eq? (element-boundary? k) 'measured) (set-element-boundary?! k #f))))
      (set! layouts (add1 layouts))
      (define s (constraints-clamp c* (own-size el c*)))
      ;; its painter may draw what its layout decided (a scroll bar's thumb): it runs again when the
      ;; element is next painted; only a new size is damage. One that is repainted where it differs is
      ;; compared now, since the list it keeps must stay what is on screen
      (if (and (equal? s (element-size el)) (not (element-type-damage-differences? (element-type el))))
          (mark-repaint! el)
          (invalidate! el '(paint)))
      (define last-c (element-last-c el))
      (when (and last-c (not (flag? el 'measure)) (not (equal? last-c c))) (set-element-other-size! el (cons last-c (element-size el))))
      (set-element-size! el s)
      (note-overflow! el s)
      (set-element-last-c! el c)
      (clear-flag! el 'measure)
      (clear-flag! el 'asked)
      s)]))
(define (laid-out-under? el c)
  (and (not (flag? el 'measure)) (not (flag? el 'asked)) (equal? (element-last-c el) c)))

;; ---- a size that is only asked for ------------------------------------------------------------------
;;
;; A scroll area has to know whether its content would be too tall without a bar beside it, and then lays it out with one. To
;; lay it out for the question too gave each row of a long list two widths in turn: all were laid out twice, and damaged,
;; whatever had changed in one of them (rally #686). So each element keeps the size it had under the constraints before
;; these (other-size), and the question goes only into what has changed since. The hooks that it runs may write in their own
;; element's data, so those elements are marked 'asked and are laid out in any case when their turn comes.

;; While a size is asked for: what ends the question without an answer, else #f
(define asking #f)
(define (size-under el c)
  (if asking
      (layout-child! el c)
      (let/ec return
        (dynamic-wind (lambda () (set! asking (lambda () (return #f))))
                      (lambda () (layout-child! el c))
                      (lambda () (set! asking #f))))))
(define (answer-size el c)
  (define other (element-other-size el))
  (cond
    [(not (element-visible? el)) (size 0 0)]
    [(laid-out-under? el c) (element-size el)]
    [(and other (equal? (car other) c)) (cdr other)]
    ;; a program's own hook may read more of its children than the size it is given
    [(element-guarded? el) (asking)]
    [else
     (define c* (own-constraints el c))
     (mark-asked! el)
     (set! layouts (add1 layouts))
     (define s (constraints-clamp c* (call-hook el layout layout element-type-layout (asking) #:check size? c*)))
     (set-element-other-size! el (cons c s))
     s]))

;; What el's own layout makes of c. One that fails leaves el and its children as they were: each has the constraints and
;; the place that it had last, and el its size.
(define (own-size el c)
  (define before
    (if (element-guarded? el)
        (for/list ([k (in-list (element-children el))]) (vector k (element-last-c k) (element-bounds k)))
        '()))
  (call-hook el layout layout element-type-layout (begin (put-back! el before) (element-size el)) #:check size? c))
(define (put-back! el before)
  (for ([was (in-list before)])
    (define-values (k last-c b) (vector->values was))
    (when (and last-c (eq? (element-parent k) el))
      (layout-child! k last-c)
      (unless (equal? b (element-bounds k))
        (damage! k)
        (set-element-bounds! k b)
        (damage! k)
        (invalidate! k '(accessibility))))))

;; The elements that have children past their edge, with those children: a frame looks for these, since what an element that
;; does not clip shows is otherwise reckoned from its bounds (root.rkt). A type that always cuts its children off has none.
(define overflowing (make-ephemeron-hasheq))
(define (overflowing-elements [el #f]) (entries-within overflowing el))
(define (note-overflow! el s)
  (define type (element-type el))
  (define past
    (if (or (element-type-repaint-boundary? type) (element-type-child-boundaries? type))
        '()
        (for/list ([k (in-list (element-children el))] #:when (past-edge? (element-bounds k) s)) k)))
  (cond [(pair? past)
         (hash-set! overflowing el past)
         (define host (element-host (element-root el)))
         (when host ((tree-host-overflowed host) el))]
        [(hash-has-key? overflowing el) (hash-remove! overflowing el)]))
(define (past-edge? b s)
  (and (not (rect-empty? b))
       (or (< (rect-x b) 0) (< (rect-y b) 0) (> (rect-right b) (size-w s)) (> (rect-bottom b) (size-h s)))))

;; Lays a relayout boundary out again where it stands, under the constraints it last had: the root
;; does this for a boundary that something below marked. #t when its size is what it was, so nothing
;; above it has to know; #f when it changed (a type that declared itself a boundary and grew) or it
;; was never laid out, and its parent must be laid out after all.
(define (relayout! el)
  (define c (element-last-c el))
  (define before (element-size el))
  (and c (equal? (layout-child! el c) before)))

(define (place-child! el x y)
  (unless asking
    (define s (element-size el))
    (define b (place-rect x y (size-w s) (size-h s) (property el 'scale)))
    (define was (element-bounds el))
    (unless (equal? b was)
      ;; a move damages where it was and where it is; what it draws is the same, so its painter does not run. But where it moves by
      ;; part of a pixel, its box may be one wider or higher, which its painter goes by (rally #688)
      (damage! el)
      (unless (and (= (rect-w b) (rect-w was)) (= (rect-h b) (rect-h was))) (invalidate! el '(paint)))
      (set-element-bounds! el b)
      (damage! el)
      (invalidate! el '(accessibility)))))

(define (intrinsic-size el)
  (cond
    [(not (element-visible? el)) (size 0 0)]
    [(and (element-intrinsic el) (not (flag? el 'measure))) (element-intrinsic el)]
    [else
     (define s (natural-size el))
     (set-element-intrinsic! el s)
     s]))
;; The same for one that is not visible too, and not kept: for a panel that decides which of its children show.
(define (natural-size el)
  (define s (call-hook el layout intrinsic element-type-intrinsic (element-size el) #:check size?))
  (define w (property el 'width)) (define h (property el 'height))
  (size (max (property el 'min-width) (or w (size-w s))) (max (property el 'min-height) (or h (size-h s)))))

;; ---- narrower than natural -------------------------------------------------------------------------

(define (min-content-width el)
  (cond
    [(not (element-visible? el)) #f]
    [else
     (define cached (element-min-content el))
     (cond
       [(not (eq? cached 'unknown)) cached]
       [else
        ;; a width that was given is the width
        (define m (and (not (property el 'width)) (call-hook el layout min-content element-type-min-content #f)))
        (define v (and m (min (property el 'max-width) (max (property el 'min-width) m))))
        ;; a leaf is cheap to ask again, and most are asked only once
        (when (pair? (element-children el)) (set-element-min-content! el v))
        v])]))
;; The width el cannot go under: its minimum, or its natural width when it says none. What scrolls loses nothing in a narrower place.
(define (narrowest el)
  (cond [(min-content-width el)]
        [(and (element-type-pans (element-type el)) (not (property el 'width))) (property el 'min-width)]
        [else (size-w (intrinsic-size el))]))
;; What a child that grows is never squeezed below in a row: the narrowest it says it can be, or its minimum where it says nothing.
(define (least el) (or (min-content-width el) (property el 'min-width)))

;; Natural widths cut to fit avail together: each gives up in proportion to what it has above its
;; minimum, and none goes under it.
(define (shrink naturals minimums avail)
  (define over (- (apply + naturals) avail))
  (define slack (for/sum ([n (in-list naturals)] [m (in-list minimums)]) (max 0 (- n m))))
  (if (or (<= over 0) (<= slack 0))
      naturals
      (for/list ([n (in-list naturals)] [m (in-list minimums)])
        (- n (* (max 0 (- n m)) (min 1 (/ over slack)))))))

;; What is left of a line, shared by weight among the children that grow: a list of widths. None gets less than its least: one whose
;; share is under that has its least, and the others share the rest again. Where not even these fit, the line is too long.
(define (share-out growing left)
  (define leasts (map least growing))
  (let again ([fixed (map (lambda (_) #f) growing)])      ; each one's width, where that is settled
    (define rest (max 0 (- left (for/sum ([f (in-list fixed)]) (or f 0)))))
    (define weight (for/sum ([k (in-list growing)] [f (in-list fixed)] #:unless f) (property k 'grow)))
    (define widths (for/list ([k (in-list growing)] [f (in-list fixed)]) (or f (* rest (/ (property k 'grow) weight)))))
    (if (andmap >= widths leasts)
        widths
        (again (for/list ([f (in-list fixed)] [w (in-list widths)] [m (in-list leasts)]) (or f (and (< w m) m)))))))

;; ---- stack ------------------------------------------------------------------------------------------

;; orientation: 'vertical or 'horizontal; gap between children; padding around them;
;; align: across the stack, 'stretch (default), 'start, 'center or 'end (a child's align-self wins).
(define (stack-properties el)
  (values (property el 'orientation) (property el 'gap) (property el 'padding) (property el 'align)))
;; The children a panel lays out; the others (a popup) are laid out at no size where they are.
(define (shown el)
  (for ([k (in-list (element-children el))] #:unless (element-in-flow? k))
    (layout-child! k (tight 0 0)) (place-child! k 0 0))
  (filter element-in-flow? (element-children el)))

(define (in-flow-children el) (filter element-in-flow? (element-children el)))
(define (stack-intrinsic el)
  (define-values (o gap pad align) (stack-properties el))
  (define kids (in-flow-children el))
  (define sizes (map intrinsic-size kids))
  (define main (+ (for/sum ([s (in-list sizes)]) (if (eq? o 'vertical) (size-h s) (size-w s)))
                  (* gap (max 0 (sub1 (length kids))))))
  (define cross (for/fold ([m 0]) ([s (in-list sizes)]) (max m (if (eq? o 'vertical) (size-w s) (size-h s)))))
  (if (eq? o 'vertical) (size (+ cross (* 2 pad)) (+ main (* 2 pad))) (size (+ main (* 2 pad)) (+ cross (* 2 pad)))))

(define (stack-min-content el)
  (define-values (o gap pad align) (stack-properties el))
  (define kids (in-flow-children el))
  (and (for/or ([k (in-list kids)]) (min-content-width k))
       (+ (* 2 pad)
          (if (eq? o 'vertical)
              (for/fold ([m 0]) ([k (in-list kids)]) (max m (narrowest k)))
              (+ (for/sum ([k (in-list kids)]) (if (> (property k 'grow) 0) (least k) (narrowest k))) (* gap (max 0 (sub1 (length kids)))))))))

(define (stack-layout el c0)
  (define-values (o gap pad align) (stack-properties el))
  (define v? (eq? o 'vertical))
  (define c (constraints-deflate c0 (* 2 pad) (* 2 pad)))
  (define kids (shown el))
  (define cross-max (if v? (constraints-max-w c) (constraints-max-h c)))
  (define main-max (if v? (constraints-max-h c) (constraints-max-w c)))
  (define (a-of k) (or (property k 'align-self) align))
  ;; across: stretched children are given exactly the cross size when it is bounded
  (define (cross-c k)
    (if (and (eq? (a-of k) 'stretch) (< cross-max +inf.0)) (values cross-max cross-max) (values 0 cross-max)))
  (define (child-c k main-lo main-hi)
    (define-values (lo hi) (cross-c k))
    (if v? (constraints lo hi main-lo main-hi) (constraints main-lo main-hi lo hi)))
  (define (main-of s) (if v? (size-h s) (size-w s)))
  (define (cross-of s) (if v? (size-w s) (size-h s)))
  (define gaps (* gap (max 0 (sub1 (length kids)))))
  (define sizes (make-hasheq))     ; child -> what it was laid out to
  (define (lay! k c) (hash-set! sizes k (layout-child! k c)))
  (define (sum-of ks) (for/sum ([k (in-list ks)]) (main-of (hash-ref sizes k))))
  ;; in a row of a given width, the children that can go narrower than natural are sized after the rest
  (define bounded-row? (and (not v?) (< main-max +inf.0)))
  (define-values (growing narrowable rigid)
    (for/fold ([growing '()] [narrowable '()] [rigid '()]) ([k (in-list (reverse kids))])
      (cond [(> (property k 'grow) 0) (values (cons k growing) narrowable rigid)]
            [(and bounded-row? (min-content-width k)) (values growing (cons k narrowable) rigid)]
            [else (values growing narrowable (cons k rigid))])))
  ;; first the other children that do not grow, at their natural main size
  (for ([k (in-list rigid)]) (lay! k (child-c k 0 +inf.0)))
  (unless (null? narrowable)
    (define room (- main-max gaps (sum-of rigid) (for/sum ([k (in-list growing)]) (least k))))
    (define naturals (for/list ([k (in-list narrowable)]) (size-w (intrinsic-size k))))
    (define widths (shrink naturals (map min-content-width narrowable) (max 0 room)))
    (for ([k (in-list narrowable)] [n (in-list naturals)] [w (in-list widths)])
      (lay! k (if (= w n) (child-c k 0 +inf.0) (child-c k w w)))))
  (define used (+ gaps (sum-of rigid) (sum-of narrowable)))
  ;; then the growing ones share what is left, by weight (natural size when nothing bounds the stack); in a row none goes under its
  ;; longest word
  (cond
    [(null? growing) (void)]
    [(= main-max +inf.0) (for ([k (in-list growing)]) (lay! k (child-c k 0 +inf.0)))]
    [else
     (define left (max 0 (- main-max used)))
     (define weight (for/sum ([k (in-list growing)]) (property k 'grow)))
     (define mains (if v? (for/list ([k (in-list growing)]) (* left (/ (property k 'grow) weight))) (share-out growing left)))
     (for ([k (in-list growing)] [m (in-list mains)]) (lay! k (child-c k m m)))])
  (define main-total (+ gaps (sum-of kids)))
  (define cross-total (for/fold ([m (if (< cross-max +inf.0) (if (constraints-tight? c) cross-max 0) 0)]) ([k (in-list kids)])
                        (max m (cross-of (hash-ref sizes k)))))
  (define cross-size (if (and (< cross-max +inf.0) (for/or ([k (in-list kids)]) (eq? (a-of k) 'stretch))) cross-max cross-total))
  (define outer (constraints-clamp c0 (if v? (size (+ cross-size (* 2 pad)) (+ main-total (* 2 pad)))
                                     (size (+ main-total (* 2 pad)) (+ cross-size (* 2 pad))))))
  ;; place: along the main axis in order (right to left for a horizontal stack under 'rtl)
  (define rtl? (and (not v?) (eq? (property el 'direction) 'rtl)))
  (define start-right? (and v? (eq? (property el 'direction) 'rtl)))
  (define inner-cross (- (if v? (size-w outer) (size-h outer)) (* 2 pad)))
  (for/fold ([at pad]) ([k (in-list kids)])
    (define s (hash-ref sizes k))
    (define spare (- inner-cross (cross-of s)))
    ;; across a column, the start is the right where the direction is right to left
    (define off (+ pad (case (a-of k)
                         [(center) (/ spare 2)]
                         [(end) (if start-right? 0 spare)]
                         [else (if start-right? spare 0)])))
    (cond [v? (place-child! k off at)]
          [rtl? (place-child! k (- (size-w outer) at (size-w s)) off)]
          [else (place-child! k at off)])
    (+ at (main-of s) gap))
  outer)

(define-element stack
  #:properties (properties [orientation 'vertical measure #:contract (or/c 'vertical 'horizontal)] [gap 0 measure #:contract (>=/c 0)] [padding 0 measure #:contract (>=/c 0)] [align 'stretch measure #:contract (or/c 'start 'center 'end 'stretch)])
  #:intrinsic stack-intrinsic
  #:min-content stack-min-content
  #:layout stack-layout
  #:role 'group)

;; Rows and columns: the stack element type laid out along one axis. They take a stack's keywords
;; but #:orientation; `stack` itself is for controls whose axis is a parameter (a toolbar).
(define (axis-procedure name orientation)
  (define make (element-maker name stack-type))
  (element-constructor-of name
                          (make-keyword-procedure
                           (lambda (kws vals . kids) (keyword-apply make kws vals kids #:orientation orientation)))
                          stack-type #:without '(orientation)))
(define-constructor row stack-type '() '(orientation) (axis-procedure 'row 'horizontal))
(define-constructor column stack-type '() '(orientation) (axis-procedure 'column 'vertical))
(define (row? v) (and (stack? v) (eq? (property v 'orientation) 'horizontal)))
(define (column? v) (and (stack? v) (eq? (property v 'orientation) 'vertical)))

;; ---- wrap-row ---------------------------------------------------------------------------------------

;; Children beside each other at their natural widths, on as many lines as the width needs (rally #216). gap is between
;; the children of a line, line-gap between lines; align says where a child is in the height of its line. A child
;; that is wider than a whole line gets that line's width, or what its longest word takes. Those that grow share what is left of their own line.
(define (wrap-intrinsic el)
  (define gap (property el 'gap)) (define pad (property el 'padding))
  (define sizes (map intrinsic-size (in-flow-children el)))
  (size (+ (* 2 pad) (apply + (map size-w sizes)) (* gap (max 0 (sub1 (length sizes)))))
        (+ (* 2 pad) (apply max 0 (map size-h sizes)))))
(define (wrap-min-content el)
  (define kids (in-flow-children el))
  (and (pair? kids) (+ (* 2 (property el 'padding)) (apply max (map narrowest kids)))))

;; Items in lines, each no wider than avail unless one item alone is: a list of lists, in order.
(define (break-lines items width-of gap avail)
  (define-values (lines line used)
    (for/fold ([lines '()] [line '()] [used 0]) ([item (in-list items)])
      (define w (width-of item))
      (cond [(null? line) (values lines (list item) w)]
            [(<= (+ used gap w) avail) (values lines (cons item line) (+ used gap w))]
            [else (values (cons (reverse line) lines) (list item) w)])))
  (reverse (if (null? line) lines (cons (reverse line) lines))))

(define (wrap-layout el c0)
  (define gap (property el 'gap)) (define pad (property el 'padding))
  (define c (constraints-deflate c0 (* 2 pad) (* 2 pad)))
  (define avail (constraints-max-w c))
  (define widths (for/hasheq ([k (in-list (shown el))]) (let ([w (size-w (intrinsic-size k))]) (values k (if (<= w avail) w (min w (max avail (least k))))))))
  (define (natural k) (hash-ref widths k))
  (define lines (break-lines (in-flow-children el) natural gap avail))
  (define (line-width line width-of) (+ (for/sum ([k (in-list line)]) (width-of k)) (* gap (sub1 (length line)))))
  ;; the width of each child of a line, its share of what is left there included; all the width there is, when that is bounded
  (define (widths-in line)
    (define weight (for/sum ([k (in-list line)]) (property k 'grow)))
    (define left (if (and (> weight 0) (< avail +inf.0)) (max 0 (- avail (line-width line natural))) 0))
    (for/list ([k (in-list line)])
      (+ (natural k) (if (> left 0) (* left (/ (property k 'grow) weight)) 0))))
  (define sizes
    (for*/hasheq ([line (in-list lines)] [(k w) (in-parallel line (widths-in line))])
      (values k (layout-child! k (constraints (if (> (property k 'grow) 0) w 0) w 0 +inf.0)))))
  (define (size-of k) (hash-ref sizes k))
  (define heights (for/list ([line (in-list lines)]) (apply max (map (lambda (k) (size-h (size-of k))) line))))
  (define outer
    (constraints-clamp c0 (size (+ (* 2 pad) (for/fold ([m 0]) ([line (in-list lines)]) (max m (line-width line (lambda (k) (size-w (size-of k)))))))
                                (+ (* 2 pad) (apply + heights) (* (property el 'line-gap) (max 0 (sub1 (length lines))))))))
  (define rtl? (eq? (property el 'direction) 'rtl))
  (for/fold ([y pad]) ([line (in-list lines)] [h (in-list heights)])
    (for/fold ([x pad]) ([k (in-list line)])
      (define s (size-of k))
      (define spare (- h (size-h s)))
      (place-child! k (if rtl? (- (size-w outer) x (size-w s)) x)
                    (+ y (case (or (property k 'align-self) (property el 'align)) [(center) (floor (/ spare 2))] [(end) spare] [else 0])))
      (+ x (size-w s) gap))
    (+ y h (property el 'line-gap)))
  outer)

(define-element wrap-row
  #:properties (properties [gap 0 measure #:contract (>=/c 0)] [line-gap 0 measure #:contract (>=/c 0)]
                           [padding 0 measure #:contract (>=/c 0)]
                           [align 'center measure #:contract (or/c 'start 'center 'end)])
  #:intrinsic wrap-intrinsic
  #:min-content wrap-min-content
  #:layout wrap-layout
  #:role 'group)

;; ---- grid -------------------------------------------------------------------------------------------

;; Tracks: a number (pixels), 'auto (the largest natural size of the single-span children in it), or
;; (fr n), a share of what is left.
(struct fr (weight) #:transparent)
(define (px n) n)
(define auto 'auto)

(define (place-of k) (values (property k 'grid-row) (property k 'grid-column) (property k 'row-span) (property k 'column-span)))

;; The tracks' sizes along one axis: avail is the space for tracks (+inf.0 when unbounded); natural
;; gives a child's natural size on this axis; index and span read a child's placement on it.
(define (track-sizes tracks kids avail gap natural index span)
  (define n (length tracks))
  (define autos
    (for/vector ([t (in-list tracks)] [i (in-naturals)])
      (if (or (eq? t 'auto) (and (fr? t) (= avail +inf.0)))
          (for/fold ([m 0]) ([k (in-list kids)] #:when (and (= (index k) i) (= (span k) 1)))
            (max m (natural k)))
          0)))
  (define fixed (for/sum ([t (in-list tracks)] [i (in-naturals)])
                  (cond [(number? t) t] [(and (fr? t) (< avail +inf.0)) 0] [else (vector-ref autos i)])))
  (define weights (for/sum ([t (in-list tracks)]) (if (fr? t) (fr-weight t) 0)))
  (define left (if (< avail +inf.0) (max 0 (- avail fixed (* gap (max 0 (sub1 n))))) 0))
  (for/list ([t (in-list tracks)] [i (in-naturals)])
    (cond [(number? t) t]
          [(and (fr? t) (< avail +inf.0) (> weights 0)) (* left (/ (fr-weight t) weights))]
          [else (vector-ref autos i)])))

(define (offsets sizes gap) (for/fold ([acc '(0)] #:result (reverse acc)) ([s (in-list sizes)]) (cons (+ (car acc) s gap) acc)))
(define (span-size sizes gap i n)
  (define ss (take (drop sizes (min i (length sizes))) (max 0 (min n (- (length sizes) i)))))
  (+ (apply + ss) (* gap (max 0 (sub1 (length ss))))))

(define (grid-tracks el)
  (values (property el 'columns) (property el 'rows) (property el 'column-gap) (property el 'row-gap) (property el 'padding)))

(define (grid-intrinsic el)
  (define-values (cols rows cgap rgap pad) (grid-tracks el))
  (define kids (in-flow-children el))
  (define cs (track-sizes cols kids +inf.0 cgap (lambda (k) (size-w (intrinsic-size k)))
                          (lambda (k) (property k 'grid-column)) (lambda (k) (property k 'column-span))))
  (define rs (track-sizes rows kids +inf.0 rgap (lambda (k) (size-h (intrinsic-size k)))
                          (lambda (k) (property k 'grid-row)) (lambda (k) (property k 'row-span))))
  (size (+ (span-size cs cgap 0 (length cs)) (* 2 pad)) (+ (span-size rs rgap 0 (length rs)) (* 2 pad))))

(define (column-of k) (property k 'grid-column))
(define (column-span-of k) (property k 'column-span))

(define (grid-min-content el)
  (define-values (cols rows cgap rgap pad) (grid-tracks el))
  (define kids (in-flow-children el))
  (and (for/or ([k (in-list kids)]) (min-content-width k))
       (let ([cs (track-sizes cols kids +inf.0 cgap narrowest column-of column-span-of)])
         (+ (span-size cs cgap 0 (length cs)) (* 2 pad)))))

;; The column widths when the natural ones do not fit: the auto columns give width up, and each share
;; of what is left keeps at least what its children cannot go under.
(define (fit-columns cols widths kids avail gap)
  (cond
    [(or (= avail +inf.0)
         (<= (span-size widths gap 0 (length widths)) avail)
         (not (for/or ([k (in-list kids)]) (min-content-width k))))
     widths]
    [else
     (define least (track-sizes cols kids +inf.0 gap narrowest column-of column-span-of))
     (define taken (+ (* gap (max 0 (sub1 (length cols))))
                      (for/sum ([t (in-list cols)] [w (in-list widths)] [l (in-list least)])
                        (cond [(number? t) w] [(fr? t) l] [else 0]))))
     (define autos (for/list ([t (in-list cols)] [w (in-list widths)] #:when (eq? t 'auto)) w))
     (define lows (for/list ([t (in-list cols)] [l (in-list least)] #:when (eq? t 'auto)) l))
     (for/fold ([out '()] [cut (shrink autos lows (max 0 (- avail taken)))] #:result (reverse out))
               ([t (in-list cols)] [w (in-list widths)] [l (in-list least)])
       (cond [(eq? t 'auto) (values (cons (car cut) out) (cdr cut))]
             [(fr? t) (values (cons l out) cut)]
             [else (values (cons w out) cut)]))]))

(define (grid-layout el c0)
  (define-values (cols rows cgap rgap pad) (grid-tracks el))
  (define c (constraints-deflate c0 (* 2 pad) (* 2 pad)))
  (define kids (shown el))
  (define cs (fit-columns cols
                          (track-sizes cols kids (constraints-max-w c) cgap (lambda (k) (size-w (intrinsic-size k)))
                                       column-of column-span-of)
                          kids (constraints-max-w c) cgap))
  ;; rows: a child's natural height at the width its columns give it
  (define (height-at k)
    (size-h (layout-child! k (constraints 0 (span-size cs cgap (property k 'grid-column) (property k 'column-span)) 0 +inf.0))))
  (define rs (track-sizes rows kids (constraints-max-h c) rgap height-at
                          (lambda (k) (property k 'grid-row)) (lambda (k) (property k 'row-span))))
  (define xs (offsets cs cgap)) (define ys (offsets rs rgap))
  (define rtl? (eq? (property el 'direction) 'rtl))
  (define w (span-size cs cgap 0 (length cs)))
  (for ([k (in-list kids)])
    (define-values (r col rspan cspan) (place-of k))
    (define cw (span-size cs cgap col cspan)) (define rh (span-size rs rgap r rspan))
    (layout-child! k (tight cw rh))
    (define x (list-ref xs (min col (length cs))))
    (place-child! k (+ pad (if rtl? (- w x cw) x)) (+ pad (list-ref ys (min r (length rs))))))
  (constraints-clamp c0 (size (+ w (* 2 pad)) (+ (span-size rs rgap 0 (length rs)) (* 2 pad)))))

(define tracks/c (listof (or/c (>=/c 0) 'auto fr?)))
(define-element grid
  #:properties (properties [columns (list (fr 1)) measure #:contract tracks/c] [rows (list 'auto) measure #:contract tracks/c]
                 [column-gap 0 measure #:contract (>=/c 0)] [row-gap 0 measure #:contract (>=/c 0)] [padding 0 measure #:contract (>=/c 0)])
  #:intrinsic grid-intrinsic
  #:min-content grid-min-content
  #:layout grid-layout
  #:role 'group)
