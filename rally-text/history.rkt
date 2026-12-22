#lang racket/base
;; The undo tree (docs/TEXT-ENGINE-DESIGN.md §4.2): undo applies the inverse of the last change;
;; an edit made after an undo starts a new branch instead of discarding the undone one.
;;
;; Structure (recorded in §8): a history is an immutable value, a table of nodes by number and the
;; current node. The root (0) is the document as it was opened. Every other node holds its step: the change
;; from its parent's document to its own, the inverse, the selections before and after and the time. Each node
;; remembers the child it was last left by, so Redo after Undo goes back down the same branch, and a caller may
;; name another child to take a different branch. Grouping (consecutive typing as one step) composes the new
;; change into the current node, which is exact for the text (changes.rkt); it is refused once the node has
;; children, so a branch is never rewritten.
;;
;; A change that is no step of the person's (history-map; rally #161) becomes part of every node's document. The
;; steps that meet at the current node are then for a document that is no more, so each holds what changed there
;; as `pending`, on its end nearer the current node, and is rebased (changes-rebase) when undo or redo comes to
;; it. That gives what the change is on the step's other side, which the steps meeting there hold in turn. So a
;; program that edits all day costs each of its edits a composition, not a walk of the tree. The step's other
;; direction is the exact inverse of the rebased one, so redo gives back what undo took. A step that has nothing
;; left to do, because a program deleted what it typed, is passed over.
(require "changes.rkt" "markers.rkt")
(provide history? empty-history history-record history-map history-undo history-redo
         history-can-undo? history-can-redo? history-current history-children history-node-time
         history-node-count)

(struct hnode (parent changes inverse sel-before sel-after time children last-child pending) #:transparent)
(struct history (nodes current next) #:transparent)

(define empty-history (history (hasheqv 0 (hnode #f #f #f #f #f 0 '() #f #f)) 0 1))

(define (node h id) (hash-ref (history-nodes h) id))
(define (history-node-count h) (hash-count (history-nodes h)))
(define (history-children h [id (history-current h)]) (reverse (hnode-children (node h id))))
(define (history-node-time h [id (history-current h)]) (hnode-time (node h id)))

;; ---- carrying the steps through a change that is none of them ---------------------------------------

;; c after the pending change p, either of which may be #f, for none.
(define (then p c) (cond [(not p) c] [(not c) p] [else (changes-compose p c)]))

;; id's document changed by c: the steps that meet there hold it, but for the step to node `except`.
(define (hold nodes id c except)
  (define n (hash-ref nodes id))
  (for/fold ([nodes nodes]) ([step (in-list (if (hnode-parent n) (cons id (hnode-children n)) (hnode-children n)))]
                             #:unless (eqv? step except))
    (define s (hash-ref nodes step))
    (hash-set nodes step (struct-copy hnode s [pending (then (hnode-pending s) c)]))))

;; The history after the current node's document changed by c, which is no step and is never undone.
(define (history-map h c)
  (if (changes-empty? c) h (struct-copy history h [nodes (hold (history-nodes h) (history-current h) c #f)])))

;; The step to node id with nothing pending. up?: the current node is id, else its parent; t is its text.
(define (settle h id up? t)
  (define n (node h id))
  (define p (hnode-pending n))
  (cond
    [(not p) h]
    [else
     (define-values (go far) (changes-rebase (if up? (hnode-inverse n) (hnode-changes n)) p))
     (define back (changes-invert go t))
     (define (moved sel c) (and sel (selection-map sel c)))
     (define n2 (struct-copy hnode n [pending #f]
                             [changes (if up? back go)] [inverse (if up? go back)]
                             [sel-before (moved (hnode-sel-before n) (if up? far p))]
                             [sel-after (moved (hnode-sel-after n) (if up? p far))]))
     (struct-copy history h [nodes (hold (hash-set (history-nodes h) id n2) (if up? (hnode-parent n) id) far id)])]))

;; Whether a step from node id on, up or down the branch last left, has something to do. c: what is pending at
;; id beyond what its steps hold, or #f.
(define (more? h id c up?)
  (define step (if up? (and (hnode-parent (node h id)) id) (hnode-last-child (node h id))))
  (and step
       (let* ([n (node h step)] [change (if up? (hnode-inverse n) (hnode-changes n))] [p (then (hnode-pending n) c)])
         (define-values (go far) (if p (changes-rebase change p) (values change #f)))
         (or (not (changes-empty? go))
             (more? h (if up? (hnode-parent n) step) far up?)))))
(define (history-can-undo? h) (more? h (history-current h) #f #t))
(define (history-can-redo? h) (more? h (history-current h) #f #f))

;; ---- recording and moving ---------------------------------------------------------------------------

;; Records a change of t, the current node's text. group?: add it to the current node's step instead of making
;; a new one, when that node is not the root and has no children.
(define (history-record h c t #:selection-before [sb #f] #:selection-after [sa #f] #:time [time 0] #:group? [group? #f])
  (define cur (history-current h))
  (cond
    [(changes-empty? c) h]
    [(and group? (not (zero? cur)) (null? (hnode-children (node h cur))))
     (define h2 (settle h cur #t t))
     (define n (node h2 cur))
     (define n2 (struct-copy hnode n
                             [changes (changes-compose (hnode-changes n) c)]
                             [inverse (changes-compose (changes-invert c t) (hnode-inverse n))]
                             [sel-after sa] [time time]))
     (struct-copy history h2 [nodes (hash-set (history-nodes h2) cur n2)])]
    [else
     (define n (node h cur))
     (define id (history-next h))
     (define nodes (hash-set (history-nodes h) cur
                             (struct-copy hnode n [children (cons id (hnode-children n))] [last-child id])))
     (history (hash-set nodes id (hnode cur c (changes-invert c t) sb sa time '() #f #f)) id (add1 id))]))

;; Three #f when there is nothing to undo; otherwise the history one step up, the change to apply to t, the
;; current node's text, and the selection to restore.
(define (history-undo h t)
  (cond
    [(not (history-can-undo? h)) (values #f #f #f)]
    [else
     (let loop ([h h])
       (define cur (history-current h))
       (define settled (settle h cur #t t))
       (define n (node settled cur))
       (define p (hnode-parent n))
       (define up (history (hash-set (history-nodes settled) p (struct-copy hnode (node settled p) [last-child cur]))
                           p (history-next h)))
       (if (changes-empty? (hnode-inverse n)) (loop up) (values up (hnode-inverse n) (hnode-sel-before n))))]))

;; Three #f when there is nothing to redo; otherwise the history one step down (to the child last left, or to
;; child), the change to apply to t, the current node's text, and the selection to restore.
(define (history-redo h t [child #f])
  (define (down h id)
    (define settled (settle h id #f t))
    (values (struct-copy history settled [current id]) (node settled id)))
  (cond
    [child
     (unless (memv child (hnode-children (node h (history-current h))))
       (raise-argument-error 'history-redo "a child of the current step" child))
     (define-values (h2 n) (down h child))
     (values h2 (hnode-changes n) (hnode-sel-after n))]
    [(not (history-can-redo? h)) (values #f #f #f)]
    [else
     (let loop ([h h])
       (define-values (h2 n) (down h (hnode-last-child (node h (history-current h)))))
       (if (changes-empty? (hnode-changes n)) (loop h2) (values h2 (hnode-changes n) (hnode-sel-after n))))]))
