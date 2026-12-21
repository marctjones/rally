#lang racket/base
;; The undo tree (docs/TEXT-ENGINE-DESIGN.md §4.2): undo applies the inverse of the last change;
;; an edit made after an undo starts a new branch instead of discarding the undone one.
;;
;; Structure (recorded in §8): a history is an immutable value, a table of nodes by number and the
;; current node. The root (0) is the document as it was opened. Every other node holds the change
;; from its parent's document to its own, the inverse, the selections before and after (any value;
;; Layer 4 stores selections) and the time. Each node remembers the child it was last left by, so
;; Redo after Undo goes back down the same branch, and a caller may name another child to take a
;; different branch. Grouping (consecutive typing as one step) composes the new change into the
;; current node, which is exact for the text (changes.rkt); it is refused once the node has
;; children, so a branch is never rewritten.
(require "changes.rkt")
(provide history? empty-history history-record history-undo history-redo
         history-can-undo? history-can-redo? history-current history-children history-node-time
         history-node-count)

(struct hnode (parent changes inverse sel-before sel-after time children last-child) #:transparent)
(struct history (nodes current next) #:transparent)

(define empty-history (history (hasheqv 0 (hnode #f #f #f #f #f 0 '() #f)) 0 1))

(define (node h id) (hash-ref (history-nodes h) id))
(define (history-node-count h) (hash-count (history-nodes h)))
(define (history-children h [id (history-current h)]) (reverse (hnode-children (node h id))))
(define (history-node-time h [id (history-current h)]) (hnode-time (node h id)))
(define (history-can-undo? h) (not (zero? (history-current h))))
(define (history-can-redo? h) (pair? (hnode-children (node h (history-current h)))))

;; Records a change (and its inverse) made at the current node. group?: add it to the current
;; node's step instead of making a new one, when that node is not the root and has no children.
(define (history-record h c inv #:selection-before [sb #f] #:selection-after [sa #f] #:time [time 0] #:group? [group? #f])
  (define cur (history-current h))
  (define n (node h cur))
  (cond
    [(changes-empty? c) h]
    [(and group? (not (zero? cur)) (null? (hnode-children n)))
     (define n2 (struct-copy hnode n
                             [changes (changes-compose (hnode-changes n) c)]
                             [inverse (changes-compose inv (hnode-inverse n))]
                             [sel-after sa] [time time]))
     (history (hash-set (history-nodes h) cur n2) cur (history-next h))]
    [else
     (define id (history-next h))
     (define nodes (hash-set (history-nodes h) cur
                             (struct-copy hnode n [children (cons id (hnode-children n))] [last-child id])))
     (history (hash-set nodes id (hnode cur c inv sb sa time '() #f)) id (add1 id))]))

;; Three #f at the root; otherwise the history one step up, the change to apply and the selection to restore.
(define (history-undo h)
  (define cur (history-current h))
  (cond
    [(zero? cur) (values #f #f #f)]
    [else
     (define n (node h cur))
     (define p (hnode-parent n))
     (define nodes (hash-set (history-nodes h) p (struct-copy hnode (node h p) [last-child cur])))
     (values (history nodes p (history-next h)) (hnode-inverse n) (hnode-sel-before n))]))

;; Three #f when there is nothing to redo; otherwise the history one step down (the child last left, or
;; child), the change to apply and the selection to restore.
(define (history-redo h [child #f])
  (define n (node h (history-current h)))
  (define id (or child (hnode-last-child n)))
  (cond
    [(not id) (values #f #f #f)]
    [(not (memv id (hnode-children n))) (raise-argument-error 'history-redo "a child of the current step" id)]
    [else
     (define c (node h id))
     (values (history (history-nodes h) id (history-next h)) (hnode-changes c) (hnode-sel-after c))]))
