#lang racket/base
(#%declare #:unlimited-compile)
;; Dock layouts and their edits (layer 2; docs/DESIGN.md §11, rally #124): how a window's panes are
;; arranged, as one immutable value, and each change a person can make to it, as another. Pure: no
;; element, no drawing. elements/dock.rkt draws a layout and reports edits; the application keeps the
;; layout wherever it keeps its state, and dock-apply makes the next one.
;;
;;   (dock-layout center side ...)            the middle, and at most one side panel per side
;;   (dock-side side content #:size 240 #:open? #t)   side: 'start, 'end or 'bottom; size in pixels
;;   (dock-split axis children [weights])     two or more nodes in a row ('horizontal) or a column
;;                                            ('vertical), sharing the room by weight
;;   (dock-tabs panes [selected])             a tab group: pane ids, and the one that shows
;;
;; A node is a split or a tab group. A pane id is any value but #f, compared with equal?, and is in a
;; layout once. Start and end, not left and right: a dock under direction 'rtl mirrors its layout.
;;
;; A path names a node: the part it is in ('center, 'start, 'end or 'bottom), then the index of a child
;; at each split on the way down: '(center) is the middle's node, '(center 1 0) the first child of
;; its second child.
;;
;; Edits, each a dock-edit:
;;   (dock-move-tab-edit pane path index)   the pane into the tab group at path, before its index-th other tab.
;;                                          A path of a side the layout has not got, '(end), makes that side with the pane (#160)
;;   (dock-split-edit pane path edge)       the pane into a new tab group at an edge of the node at path
;;   (dock-resize-edit path weights)        new weights for the split at path
;;   (dock-resize-side-edit side size)      a new size for a side panel
;;   (dock-close-edit pane)  (dock-select-edit pane)
;;
;; (dock-apply layout edit) reads an edit's paths in the layout it is given. An edit that names a pane
;; or a node the layout does not have changes nothing: a stale edit is harmless. After a move, a split
;; or a close the layout is tidied: a tab group left empty goes, a split left with one child becomes
;; that child, and a split directly inside another of its axis is spliced into it.
(require racket/contract/base racket/list racket/match)

(define pane-id/c (not/c #f))
(define side/c (or/c 'start 'end 'bottom))
(define axis/c (or/c 'horizontal 'vertical))
(define edge/c (or/c 'start 'end 'top 'bottom))
(define weight/c (and/c rational? positive?))
(define dock-path/c (cons/c (or/c 'center side/c) (listof exact-nonnegative-integer?)))
(define (dock-node? v) (or (dock-tabs? v) (dock-split? v)))
(define index/c exact-nonnegative-integer?)

(provide
 (contract-out
  [dock-tabs (->* ((listof pane-id/c)) (any/c) dock-tabs?)]
  [dock-tabs? (-> any/c boolean?)]
  [dock-tabs-panes (-> dock-tabs? list?)]
  [dock-tabs-selected (-> dock-tabs? any/c)]
  [dock-split (->* (axis/c (listof dock-node?)) ((listof weight/c)) dock-split?)]
  [dock-split? (-> any/c boolean?)]
  [dock-split-axis (-> dock-split? axis/c)]
  [dock-split-children (-> dock-split? (listof dock-node?))]
  [dock-split-weights (-> dock-split? (listof weight/c))]
  [dock-side (->* (side/c dock-node?) (#:size weight/c #:open? boolean?) dock-side?)]
  [dock-side? (-> any/c boolean?)]
  [dock-side-side (-> dock-side? side/c)]
  [dock-side-content (-> dock-side? dock-node?)]
  [dock-side-size (-> dock-side? weight/c)]
  [dock-side-open? (-> dock-side? boolean?)]
  [dock-layout (-> dock-node? dock-side? ... dock-layout?)]
  [dock-layout? (-> any/c boolean?)]
  [dock-layout-center (-> dock-layout? dock-node?)]
  [dock-layout-sides (-> dock-layout? (listof dock-side?))]
  [dock-node? (-> any/c boolean?)]
  [dock-path/c contract?]
  ;; reading a layout
  [dock-panes (-> (or/c dock-layout? dock-node?) list?)]
  [dock-find (-> dock-layout? any/c (or/c #f dock-path/c))]
  [dock-node-at (-> dock-layout? dock-path/c (or/c #f dock-node?))]
  [dock-first-group (-> dock-layout? (or/c 'center side/c) (or/c #f dock-path/c))]
  [dock-side-of (-> dock-layout? side/c (or/c #f dock-side?))]
  [dock-selected? (-> dock-layout? any/c boolean?)]
  ;; edits
  [dock-edit? (-> any/c boolean?)]
  [struct dock-move-tab-edit ([pane pane-id/c] [path dock-path/c] [index index/c])]
  [struct dock-split-edit ([pane pane-id/c] [path dock-path/c] [edge edge/c])]
  [struct dock-resize-edit ([path dock-path/c] [weights (listof weight/c)])]
  [struct dock-resize-side-edit ([side side/c] [size weight/c])]
  [struct dock-close-edit ([pane pane-id/c])]
  [struct dock-select-edit ([pane pane-id/c])]
  [dock-apply (-> dock-layout? dock-edit? dock-layout?)]
  ;; changes an application makes itself
  [dock-insert (->* (dock-layout? pane-id/c) (dock-path/c #:index (or/c #f index/c)) dock-layout?)]
  [dock-set-side-open (-> dock-layout? side/c boolean? dock-layout?)]))

;; ---- the values -------------------------------------------------------------------------------------

;; The structs check what a contract on one field cannot say, so every layout there is is a valid one.
(struct dock-tabs (panes selected) #:transparent #:name tabs-struct #:constructor-name tabs-of
  #:guard (lambda (panes selected who)
            (when (check-duplicates panes)
              (raise-arguments-error who "a pane is in the group twice" "pane" (check-duplicates panes)))
            (unless (if (null? panes) (not selected) (member selected panes))
              (raise-arguments-error who "the selected pane is not in the group" "selected" selected "panes" panes))
            (values panes selected)))
(define (dock-tabs panes [selected (and (pair? panes) (car panes))]) (tabs-of panes selected))

(struct dock-split (axis children weights) #:transparent #:name split-struct #:constructor-name split-of
  #:guard (lambda (axis children weights who)
            (unless (>= (length children) 2)
              (raise-arguments-error who "a split needs two or more children" "children" children))
            (unless (= (length children) (length weights))
              (raise-arguments-error who "a split needs one weight for each child" "children" (length children) "weights" weights))
            (values axis children weights)))
(define (dock-split axis children [weights (map (lambda (c) 1) children)]) (split-of axis children weights))

(struct dock-side (side content size open?) #:transparent #:name side-struct #:constructor-name side-of)
(define (dock-side side content #:size [size 240] #:open? [open? #t]) (side-of side content size open?))

(struct dock-layout (center sides) #:transparent #:name layout-struct #:constructor-name layout-of
  #:guard (lambda (center sides who)
            (define two (check-duplicates (map dock-side-side sides)))
            (when two (raise-arguments-error who "two side panels on one side" "side" two))
            (define twice (check-duplicates (append-map dock-panes (cons center (map dock-side-content sides)))))
            (when twice (raise-arguments-error who "a pane is in the layout twice" "pane" twice))
            (values center sides)))
(define (dock-layout center . sides) (layout-of center sides))

;; ---- reading ----------------------------------------------------------------------------------------

;; Every pane id, in the order a reader meets them: a layout's centre, then its sides.
(define (dock-panes v)
  (match v
    [(tabs-struct panes _) panes]
    [(split-struct _ children _) (append-map dock-panes children)]
    [(layout-struct center sides) (append-map dock-panes (cons center (map dock-side-content sides)))]))

(define (dock-side-of l side) (findf (lambda (s) (eq? (dock-side-side s) side)) (dock-layout-sides l)))

;; A layout's parts: 'center and the sides it has, each with its node.
(define (parts l)
  (cons (cons 'center (dock-layout-center l))
        (for/list ([s (in-list (dock-layout-sides l))]) (cons (dock-side-side s) (dock-side-content s)))))
(define (part l name)
  (define p (assq name (parts l)))
  (and p (cdr p)))

;; The path under node n of the first tab group that is ok, as a list of indices, or #f.
(define (group-path n ok?)
  (match n
    [(? dock-tabs?) (and (ok? n) '())]
    [(split-struct _ children _)
     (for/or ([c (in-list children)] [i (in-naturals)])
       (define p (group-path c ok?))
       (and p (cons i p)))]))

(define (dock-find l pane)
  (for/or ([p (in-list (parts l))])
    (define rest (group-path (cdr p) (lambda (g) (member pane (dock-tabs-panes g)))))
    (and rest (cons (car p) rest))))

(define (dock-first-group l name)
  (define n (part l name))
  (and n (cons name (group-path n (lambda (g) #t)))))

(define (dock-node-at l path)
  (for/fold ([n (part l (car path))]) ([i (in-list (cdr path))])
    (and (dock-split? n) (< i (length (dock-split-children n))) (list-ref (dock-split-children n) i))))

(define (dock-selected? l pane)
  (define path (dock-find l pane))
  (and path (equal? (dock-tabs-selected (dock-node-at l path)) pane)))

;; ---- changing nodes ---------------------------------------------------------------------------------

;; l with f applied to every part's node; f gets the part's name and its node.
(define (map-parts l f)
  (layout-of (f 'center (dock-layout-center l))
             (for/list ([s (in-list (dock-layout-sides l))])
               (match-define (side-struct side content size open?) s)
               (side-of side (f side content) size open?))))

;; l with the node at path, which it has, replaced by (f node).
(define (update-node l path f)
  (define (update n indices)
    (match* (indices n)
      [('() _) (f n)]
      [((cons i more) (split-struct axis children weights))
       (split-of axis (list-update children i (lambda (c) (update c more))) weights)]))
  (map-parts l (lambda (name n) (if (eq? name (car path)) (update n (cdr path)) n))))

;; n without pane, keeping its shape: a group may be left empty. The tab after a closed one takes its
;; place, or the one before it when it was the last.
(define (without n pane)
  (match n
    [(tabs-struct panes selected)
     (define i (index-of panes pane))
     (define left (remove pane panes))
     (cond [(not i) n]
           [(null? left) (tabs-of '() #f)]
           [(equal? selected pane) (tabs-of left (list-ref left (min i (sub1 (length left)))))]
           [else (tabs-of left selected)])]
    [(split-struct axis children weights)
     (split-of axis (for/list ([c (in-list children)]) (without c pane)) weights)]))
(define (remove-pane l pane) (map-parts l (lambda (name n) (without n pane))))

;; A tidy node for n, or #f when no pane is left in it.
(define (tidy-node n)
  (match n
    [(tabs-struct '() _) #f]
    [(? dock-tabs?) n]
    [(split-struct axis children weights)
     (define kept      ; (cons node weight) for each child, a split of the same axis giving its children
       (for*/list ([(child weight) (in-parallel children weights)]
                   [c (in-value (tidy-node child))]
                   #:when c
                   [entry (in-list (match c
                                     [(split-struct (== axis) inner inner-weights)
                                      (define total (apply + inner-weights))
                                      (for/list ([k (in-list inner)] [w (in-list inner-weights)])
                                        (cons k (/ (* weight w) total)))]
                                     [_ (list (cons c weight))]))])
         entry))
     (match kept
       ['() #f]
       [(list (cons only _)) only]
       [_ (split-of axis (map car kept) (map cdr kept))])]))
(define (tidy l) (map-parts l (lambda (name n) (or (tidy-node n) (tabs-of '() #f)))))

;; ---- edits ------------------------------------------------------------------------------------------

(struct dock-edit () #:transparent)
(struct dock-move-tab-edit dock-edit (pane path index) #:transparent)
(struct dock-split-edit dock-edit (pane path edge) #:transparent)
(struct dock-resize-edit dock-edit (path weights) #:transparent)
(struct dock-resize-side-edit dock-edit (side size) #:transparent)
(struct dock-close-edit dock-edit (pane) #:transparent)
(struct dock-select-edit dock-edit (pane) #:transparent)

(define (dock-apply l e)
  (match e
    [(dock-move-tab-edit pane path index)
     #:when (and (dock-find l pane)
                 (or (dock-tabs? (dock-node-at l path))
                     (and (= (length path) 1) (memq (car path) '(start end bottom)) (not (dock-side-of l (car path))))))
     (if (dock-tabs? (dock-node-at l path))
         (tidy (put (remove-pane l pane) pane path index))
         (let ([left (remove-pane l pane)])
           (tidy (layout-of (dock-layout-center left)
                            (append (dock-layout-sides left)
                                    (list (side-of (car path) (tabs-of (list pane) pane) 240 #t)))))))]
    [(dock-split-edit pane path edge)
     #:when (and (dock-find l pane) (dock-node-at l path))
     (define new (tabs-of (list pane) pane))
     (define axis (if (memq edge '(start end)) 'horizontal 'vertical))
     (define (split n) (dock-split axis (if (memq edge '(start top)) (list new n) (list n new))))
     ;; the pane leaves first, with the shape kept, so path still names what it named
     (tidy (open-part (update-node (remove-pane l pane) path split) (car path)))]
    [(dock-resize-edit path weights)
     #:when (match (dock-node-at l path)
              [(split-struct _ children _) (= (length weights) (length children))]
              [_ #f])
     (update-node l path (lambda (s) (split-of (dock-split-axis s) (dock-split-children s) weights)))]
    [(dock-resize-side-edit side size)
     (update-side l side (lambda (s) (side-of side (dock-side-content s) size (dock-side-open? s))))]
    [(dock-close-edit pane)
     #:when (dock-find l pane)
     (tidy (remove-pane l pane))]
    [(dock-select-edit pane)
     #:when (dock-find l pane)
     (define path (dock-find l pane))
     (open-part (update-node l path (lambda (g) (tabs-of (dock-tabs-panes g) pane))) (car path))]
    [_ l]))      ; it names what the layout does not have

;; pane, which is not in l, into the group at path before its index-th tab, selected and in view.
(define (put l pane path index)
  (define (add g)
    (define panes (dock-tabs-panes g))
    (define-values (before after) (split-at panes (min index (length panes))))
    (tabs-of (append before (list pane) after) pane))
  (open-part (update-node l path add) (car path)))

(define (update-side l side f)
  (layout-of (dock-layout-center l)
             (for/list ([s (in-list (dock-layout-sides l))]) (if (eq? (dock-side-side s) side) (f s) s))))
(define (dock-set-side-open l side open?)
  (update-side l side (lambda (s) (side-of side (dock-side-content s) (dock-side-size s) open?))))
(define (open-part l name) (if (eq? name 'center) l (dock-set-side-open l name #t)))

;; A pane the application opens: into the group at path (the centre's first), last unless index says
;; where. One already in the layout is selected where it is.
(define (dock-insert l pane [path (dock-first-group l 'center)] #:index [index #f])
  (define group (dock-node-at l path))
  (cond [(dock-find l pane) (dock-apply l (dock-select-edit pane))]
        [(dock-tabs? group) (put l pane path (or index (length (dock-tabs-panes group))))]
        [else (raise-arguments-error 'dock-insert "no tab group at that path" "path" path "layout" l)]))
