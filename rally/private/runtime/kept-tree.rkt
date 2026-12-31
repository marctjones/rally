#lang racket/base
;; A window's accessibility tree, kept from one reading to the next (layer 5; docs/DESIGN.md §7, rally #399). window-node makes
;; all of it anew, which costs what the window does. This keeps what each element gave, and reads again only the elements that
;; changed and those they are in, so a small change costs little in a window of thousands. Accessibility sessions
;; (accessibility-bridge.rkt) and the door (windows/door.rkt) read it. A window that nobody reads keeps none.
;;
;;   (window-node r)            the whole tree, made now: the root element's node, with the open overlays (menus, tooltips) after
;;                              its own children. Under a modal overlay only its nodes and those of what is above it
;;   (window-tree r) -> kept    r's kept tree, brought up to date; made when there is none. kept-top: its root node, which is what
;;                              window-node gives
;;   (kept-node k id)           the node with that id, or #f       (kept-flat k id)   the same as it is compared and sent
;;   (kept-flats k)            all of those, sorted by id
;;   (kept-focus k)             the id of the node with the focus, or #f
;;   (kept-watch! k proc) -> a thunk that ends it     (proc changed removed focus old) after each reading that found a change:
;;                              the flat nodes that are new or differ, sorted by id; the ids that went; the focus; and
;;                              (old id), a changed or removed node as it was, or #f
;;   (read-changes! r)          brings it up to date if anything changed since: for a frame hook of whoever watches. With no tree
;;                              kept it only takes the root's note of a change, which would ask for frames for ever
;;   (forget-window-tree! r)    lets go of it, unless somebody watches it
;;
;; A flat node is a node with its children as ids and its actions as names. Its content is the text-content itself, and its
;; text, what it presents and its text-bounds are left out: a thunk or an opaque value says nothing of whether the node changed.
;;
;; What is read again. The root marks each element that is invalidated, whatever for, and whole subtrees that joined the tree or
;; whose context changed (root/state.rkt's mark-accessibility!). For each marked element it and its ancestors are read again,
;; since what an element says may take in what is below it (merged names, a list's rows). What is under it is read again where
;; it is marked so, or where the element moved, was hidden, or has another context than last time: a node's bounds are
;; those in the window. An element with relations is read each time, as the names of others are part of what it says.
;; So a type whose #:semantics or #:rows reads what is neither its own, below it nor a relation invalidates its element
;; when that changes, with 'accessibility.
(require "../base/contract.rkt" racket/list "../base/geom.rkt" "../tree/element.rkt" "../tree/semantics.rkt" "../mechanisms/accessibility.rkt" "root.rkt"
         ;; the two fields of a root that are this module's own
         (only-in "root/state.rkt" root-accessibility-tree set-root-accessibility-tree! root-accessibility-marks set-root-accessibility-marks!))
(define id/c exact-positive-integer?)
(provide
 (contract-out
  [window-node (-> root? accessibility-node?)]
  [window-tree (-> root? kept?)]
  [read-changes! (-> root? any)]
  [forget-window-tree! (-> root? void?)]
  [kept? (-> any/c boolean?)]
  [kept-top (-> kept? accessibility-node?)]
  [kept-node (-> kept? id/c (or/c #f accessibility-node?))]
  [kept-flat (-> kept? id/c (or/c #f accessibility-node?))]
  [kept-flats (-> kept? (listof accessibility-node?))]
  [kept-focus (-> kept? (or/c #f id/c))]
  [kept-watch! (-> kept? (-> (listof accessibility-node?) (listof id/c) (or/c #f id/c) (-> id/c (or/c #f accessibility-node?)) any) (-> any))]))

;; entries: element -> entry, whose nodes' actions hold the element: hence the ephemerons. related: the elements with relations. nodes: id -> node. sent: id -> flat node.
(struct kept (root entries related nodes sent [top #:mutable] [focus #:mutable] [watchers #:mutable]))
;; What an element gave: nodes, or #f when it was hidden; where it was, by its layout and as it showed; its context.
(struct entry (nodes place shown context))

(define (window-tree r)
  (define k
    (or (root-accessibility-tree r)
        (let ([k (kept r (make-ephemeron-hasheq) (make-weak-hasheq) (make-hasheqv) (make-hasheqv) #f #f '())])
          (set-root-accessibility-tree! r k)
          (set-root-accessibility-marks! r (make-weak-hasheq))
          k)))
  (read-again! k)
  k)
(define (read-changes! r)
  (when (root-accessibility-dirty? r)
    (set-root-accessibility-dirty?! r #f)
    (when (root-accessibility-tree r) (window-tree r))))
(define (forget-window-tree! r)
  (define k (root-accessibility-tree r))
  (when (and k (null? (kept-watchers k)))
    (set-root-accessibility-tree! r #f)
    (set-root-accessibility-marks! r #f)))

(define (kept-node k id) (hash-ref (kept-nodes k) id #f))
(define (kept-flat k id) (hash-ref (kept-sent k) id #f))
(define (kept-flats k) (sort (hash-values (kept-sent k)) < #:key accessibility-node-id))
(define (kept-watch! k proc)
  (define watcher (box proc))      ; one procedure may watch twice
  (set-kept-watchers! k (append (kept-watchers k) (list watcher)))
  (lambda () (set-kept-watchers! k (remq watcher (kept-watchers k)))))

;; ---- the tree -------------------------------------------------------------------------------------

(define (window-node r) (with-overlays r (accessibility-window (root-element r) (accessibility-root (root-element r))) accessibility-nodes))
(define (with-overlays r n nodes-of)
  (define overlays (reverse (root-overlays r)))
  (define modal (root-modal r))
  (struct-copy accessibility-node n
               [children (append (if modal '() (accessibility-node-children n))
                                 (append-map nodes-of (if modal (memq modal overlays) overlays)))]))

(define (read-again! k)
  (define r (kept-root k))
  (define marks (root-accessibility-marks r))
  (define entries (kept-entries k)) (define related (kept-related k))
  ;; the elements to read: those marked, those with relations, and all that these are in
  (define stale (make-hasheq))
  (define (climb! el)
    (unless (hash-ref stale el #f)
      (hash-set! stale el #t)
      (define p (element-parent el))
      (when p (climb! p))))
  (define whole (make-hasheq))
  (for ([(el what) (in-hash marks)])
    (climb! el)
    (when (eq? what 'subtree) (hash-set! whole el #t)))
  (hash-clear! marks)
  (for ([el (in-list (hash-keys related))]) (climb! el))
  (define (read-element el all?)
    (define (below all?) (lambda (kid) (nodes-of kid all?)))
    (define was (hash-ref entries el #f))
    (define s (element-semantics el))
    (if (hash-empty? (semantics-relations s)) (hash-remove! related el) (hash-set! related el #t))
    (define at (element-absolute-bounds el)) (define shown (shown-bounds el))
    (define context (list (element-enabled? el) (element-off-because el) (property el 'live) (property el 'direction)))
    (define all-below?
      (or all? (hash-ref whole el #f)
          (not (and was (entry-nodes was) (equal? context (entry-context was))
                    (= (rect-x at) (rect-x (entry-place was))) (= (rect-y at) (rect-y (entry-place was)))
                    ;; a filter moves what is in el by where el is and how large
                    (equal? at shown) (equal? (entry-place was) (entry-shown was))))))
    (define n (node-of el #:semantics s #:bounds shown #:below (below all-below?)))
    (values n (lambda (nodes) (hash-set! entries el (entry nodes at shown context)))))
  (define (nodes-of el all?)
    (define was (hash-ref entries el #f))
    (cond
      [(not (element-visible? el)) (hash-set! entries el hidden) '()]
      [(and was (entry-nodes was) (not all?) (not (hash-ref stale el #f))) (entry-nodes was)]
      [else
       (define-values (n keep!) (read-element el all?))
       (define nodes (node-or-children n))
       (keep! nodes)
       nodes]))
  (define top-element (root-element r))
  (define-values (own keep!) (read-element top-element #f))
  (keep! '())
  ;; an overlay that a modal one covers is not read, so nothing is kept of it
  (define overlays (root-overlays r))
  (define seen (make-hasheq))
  (define top (with-overlays r (accessibility-window top-element own) (lambda (el) (hash-set! seen el #t) (nodes-of el #f))))
  (for ([el (in-list overlays)] #:unless (hash-ref seen el #f)) (hash-set! entries el hidden))
  (set-kept-top! k top)
  (compare! k top))
(define hidden (entry #f #f #f #f))

;; ---- what changed ---------------------------------------------------------------------------------

(define (flat n)
  (struct-copy accessibility-node n
               [actions (accessibility-node-action-names n)]
               [presents #f] [text #f] [text-bounds #f] [content (accessibility-node-read-content n)]
               [children (map accessibility-node-id (accessibility-node-children n))]))

;; Brings nodes and flats to what top holds and tells the watchers. A node that is the very one of last time has the same
;; under it, so only what was read again is looked at.
(define (compare! k top)
  (define nodes (kept-nodes k)) (define flats (kept-sent k))
  (define changed '())
  (define before (make-hasheqv))         ; id -> the flat node it was, of the changed and the removed
  (define left '())                      ; lists of ids that were a node's children, where those changed
  (define placed (make-hasheqv))         ; the ids that are such a node's now
  (let walk ([n top])
    (define id (accessibility-node-id n))
    (unless (eq? n (hash-ref nodes id #f))
      (hash-set! nodes id n)
      (define now (flat n)) (define old (hash-ref flats id #f))
      (unless (equal? now old)
        (hash-set! flats id now)
        (set! changed (cons now changed))
        (when old (hash-set! before id old))
        (define kids (accessibility-node-children now)) (define kids-before (if old (accessibility-node-children old) '()))
        (unless (equal? kids kids-before)
          (set! left (cons kids-before left))
          (for ([kid (in-list kids)]) (hash-set! placed kid #t))))
      (for-each walk (accessibility-node-children n))))
  ;; what is no node's child any more is gone, with what was under it and went nowhere else
  (define removed
    (let gone ([ids (append* left)] [removed '()])
      (for/fold ([removed removed]) ([id (in-list ids)] #:unless (hash-ref placed id #f))
        (define old (hash-ref flats id #f))
        (cond
          [old (hash-ref! before id old) (hash-remove! flats id) (hash-remove! nodes id)
               (gone (accessibility-node-children old) (cons id removed))]
          [else removed]))))
  (define focus (accessibility-focus-id (root-focused (kept-root k))))
  (unless (and (null? changed) (null? removed) (equal? focus (kept-focus k)))
    (set-kept-focus! k focus)
    (define ordered (sort changed < #:key accessibility-node-id)) (define went (sort removed <))
    (for ([w (in-list (kept-watchers k))]) ((unbox w) ordered went focus (lambda (id) (hash-ref before id #f))))))
