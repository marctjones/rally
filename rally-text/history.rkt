#lang racket/base
;; Undo: a tree of steps, and queues over it (docs/DESIGN.md section 11, "Undo by source"). Undo applies the inverse
;; of the last change; an edit made after an undo starts a new branch instead of discarding the undone one.
;;
;; There is one record for a value, however many sources change it. A step carries its source, any value the caller
;; compares with equal?. An undo queue is a name and a test on the source: it holds no state, so there may be any
;; number, and a step undone through one is undone in all. A change that no queue wants is no step: it stays in the
;; background (history-map). The history never looks inside a change or a value: change.rkt says what a kind of
;; change supplies.
;;
;; Structure: a history is an immutable value, a table of nodes by number and the current node. The root is the
;; value as it was at the start. Every other node holds its step: the change from its parent's value to its own, the
;; inverse, the selections before and after, the time, the source, the label and the group. Each node remembers the
;; child it was last left by, so Redo after Undo goes back down the same branch, and a caller may name another child
;; to take a different branch.
;;
;; Undoing the last step moves to its parent. When steps of others came after it, the undo is recorded instead, as a
;; step of its own (kind 'undo) that says which steps it undid, and redo records one (kind 'redo) that says which it
;; gave back. Nothing recorded is rewritten. Which edits on the path are undone is therefore read off the path: the
;; newest of these that names an edit decides. Such a step's change is worked out as one goal, "the value without
;; the edits that are undone": in one pass to the current node, from the oldest of them or of the edits that an 'undo
;; or 'redo in the pass is about, each of them and every 'undo
;; and 'redo is taken back (composed with its inverse) and every other change is passed (change-rebase). Working out
;; the goal, and not only the reverse of the one step, is what lets steps that built on one another be undone in any
;; order: undoing all of them composes to exactly the inverse of all, so it always gives the value of the start.
;;
;; When a step of one source is recorded below which another's undone steps wait to be redone, those are put on the
;; path first, as done and then undone (lay-out). So a new edit takes Redo away only from the queues that want it.
;;
;; A change in the background becomes part of every node's value. The steps that meet at the current node are then
;; for a value that is no more, so each holds what changed there as `pending`, on its end nearer the current node,
;; and is rebased when undo or redo comes to it. That gives what the change is on the step's other side, which the
;; steps meeting there hold in turn. So a program that edits all day costs each of its edits a composition, not a
;; walk of the tree. A step that has nothing left to do, because a program deleted what it typed, is passed over.
(require racket/list "change.rkt")
(provide undo-queue undo-queue? undo-queue-name person-queue
         history? make-history empty-history history-queues history-limit history-record history-map history-undo history-redo
         history-can-undo? history-can-redo? history-undo-step history-redo-step history-obstacle
         history-current history-children history-node-time history-node-source history-node-label history-node-undoes
         history-node-count)

(struct undo-queue (name wants?)
  #:guard (lambda (name wants? who)
            (unless (symbol? name) (raise-argument-error who "symbol?" name))
            (unless (and (procedure? wants?) (procedure-arity-includes? wants? 1))
              (raise-argument-error who "(-> any/c any/c)" wants?))
            (values name wants?)))
(define person-queue (undo-queue 'person (lambda (source) (eq? source 'person))))

;; kind: 'edit, 'undo or 'redo, and #f for the root. targets: the edits an 'undo or a 'redo is about.
;; split?: whether other nodes have its source and group.
;; pending: what the background did at the step's end nearer the current node, newest first.
(struct hnode (parent kind changes inverse sel-before sel-after time source label group split? targets children last-child pending)
  #:transparent)
;; groups: the newest node of each source and group, so that a step whose group is spread over several nodes is known.
(struct history (nodes current next root queues limit groups) #:transparent)
(define (group-key n) (cons (hnode-source n) (hnode-group n)))

(define (make-history #:queues [queues (list person-queue)] #:limit [limit 10000])
  (unless (and (pair? queues) (list? queues) (andmap undo-queue? queues))
    (raise-argument-error 'make-history "a non-empty list of undo queues" queues))
  (when (check-duplicates queues eq? #:key undo-queue-name)
    (raise-arguments-error 'make-history "two queues have one name" "queues" (map undo-queue-name queues)))
  (unless (or (not limit) (exact-positive-integer? limit)) (raise-argument-error 'make-history "(or/c exact-positive-integer? #f)" limit))
  (history (hasheqv 0 (hnode #f #f #f #f #f #f 0 #f #f #f #f '() '() #f '())) 0 1 0 queues limit (hash)))
(define empty-history (make-history))

(define (node h id) (hash-ref (history-nodes h) id))
(define (public-node who h id)
  (hash-ref (history-nodes h) id (lambda () (raise-arguments-error who "the history has no such node" "node" id))))
(define (put-node h id n) (struct-copy history h [nodes (hash-set (history-nodes h) id n)]))
(define (history-node-count h) (hash-count (history-nodes h)))
(define (history-children h [id (history-current h)]) (reverse (hnode-children (public-node 'history-children h id))))
(define (history-node-time h [id (history-current h)]) (hnode-time (public-node 'history-node-time h id)))
(define (history-node-source h [id (history-current h)]) (hnode-source (public-node 'history-node-source h id)))
(define (history-node-label h [id (history-current h)]) (hnode-label (public-node 'history-node-label h id)))
(define (history-node-undoes h [id (history-current h)])
  (define n (public-node 'history-node-undoes h id))
  (if (eq? (hnode-kind n) 'undo) (hnode-targets n) '()))

(define (wants? q source) (and ((undo-queue-wants? q) source) #t))
(define (kept? h source) (for/or ([q (in-list (history-queues h))]) (wants? q source)))
;; Whether every queue that wants the source a wants the source b as well.
(define (wanted-with? h a b) (for/and ([q (in-list (history-queues h))]) (or (not (wants? q a)) (wants? q b))))
;; The queue asked for: the first of the history's, unless one is given.
(define (queue-of who h q)
  (cond [(not q) (car (history-queues h))]
        [(memq q (history-queues h)) q]
        [else (raise-arguments-error who "the history does not keep this queue" "queue" (if (undo-queue? q) (undo-queue-name q) q)
                                     "its queues" (map undo-queue-name (history-queues h)))]))

;; ---- carrying the steps through the background ------------------------------------------------------

;; pending, newest first, with c after it: one change wherever the kind can say both.
(define (pend pending c)
  (define joined (and (pair? pending) (change-compose (car pending) c)))
  (if joined (cons joined (cdr pending)) (cons c pending)))

;; id's value changed by the changes cs, oldest first: the steps that meet there hold them, but for the step to `except`.
(define (hold h id cs except)
  (define n (node h id))
  (for/fold ([h h]) ([step (in-list (if (hnode-parent n) (cons id (hnode-children n)) (hnode-children n)))]
                     #:unless (eqv? step except))
    (define s (node h step))
    (put-node h step (struct-copy hnode s [pending (foldl (lambda (c p) (pend p c)) (hnode-pending s) cs)]))))

;; The history after the current node's value was changed by c, which is no step and is never undone.
(define (history-map h c)
  (if (change-empty? c) h (hold h (history-current h) (list c) #f)))

;; c, moved past the changes cs, oldest first, and each of them as it is after c; #f and #f when that cannot be done.
(define (pass c cs)
  (let loop ([c c] [cs cs] [far '()])
    (cond [(null? cs) (values c (reverse far))]
          [else (define-values (c* o*) (change-rebase c (car cs)))
                (if c* (loop c* (cdr cs) (cons o* far)) (values #f #f))])))

(define (map-through sel cs) (for/fold ([sel sel]) ([c (in-list cs)]) (and sel (change-map-selection c sel))))

;; The history with nothing pending on the step to node id, or #f when what is pending cannot be told from it.
;; up?: the current node is id, else its parent; v is its value.
(define (settle h id up? v)
  (define n (node h id))
  (define pending (reverse (hnode-pending n)))
  (cond
    [(null? pending) h]
    [else
     (define-values (go far) (pass (if up? (hnode-inverse n) (hnode-changes n)) pending))
     (cond
       [(not go) #f]
       [else
        (define-values (_v back) (change-apply go v))
        (define n2 (struct-copy hnode n [pending '()]
                                [changes (if up? back go)] [inverse (if up? go back)]
                                [sel-before (map-through (hnode-sel-before n) (if up? far pending))]
                                [sel-after (map-through (hnode-sel-after n) (if up? pending far))]))
        (hold (put-node h id n2) (if up? (hnode-parent n) id) (filter (lambda (c) (not (change-empty? c))) far) id)])]))

;; ---- the path, and what on it is undone -------------------------------------------------------------

;; The nodes from the current one up to, and without, the root.
(define (path-of h)
  (let loop ([id (history-current h)])
    (define parent (hnode-parent (node h id)))
    (if parent (cons id (loop parent)) '())))

;; The edits on the path that are undone, as a hash: the newest 'undo or 'redo that names one decides.
(define (undone-on h path)
  (define said
    (for*/fold ([said (hasheqv)]) ([id (in-list path)] [n (in-value (node h id))] [t (in-list (hnode-targets n))]
                                   #:unless (hash-has-key? said t))
      (hash-set said t (eq? (hnode-kind n) 'undo))))
  (for/hasheqv ([(id undone?) (in-hash said)] #:when undone?) (values id #t)))

;; The change of the current value that leaves out the edits `out` (a hash of numbers), with every 'undo and 'redo on
;; the path taken back, or #f when there is nothing to change. ids: the edits this is about, in `out` or no longer.
;; When one of the kind's changes cannot be passed or joined: #f, and the number of the step in the way ('background
;; when it is none).
(define (goal h path out ids)
  (define (taken-back? id n)
    (if (eq? (hnode-kind n) 'edit)
        (hash-has-key? out id)
        ;; one about an edit that has left the record (fold-oldest) is part of what stays
        (andmap (lambda (t) (hash-has-key? (history-nodes h) t)) (hnode-targets n))))
  ;; Where the pass begins: at the oldest edit to take back, and before the oldest that an 'undo or 'redo in the pass is
  ;; about. A 'redo can be taken back only together with the 'undo it answers.
  (define-values (from-oldest _oldest)
    (for/fold ([l '()] [oldest (for/fold ([oldest (apply min ids)]) ([id (in-hash-keys out)]) (min oldest id))])
              ([id (in-list path)] #:break (< id oldest))
      (define n (node h id))
      (values (cons id l) (if (and (pair? (hnode-targets n)) (taken-back? id n)) (apply min oldest (hnode-targets n)) oldest))))
  (let loop ([ids from-oldest] [y #f])
    (cond
      [(null? ids) (values (and y (not (change-empty? y)) y) #f)]
      [else
       (define n (node h (car ids)))
       (define past
         (cond [(taken-back? (car ids) n) (if y (change-compose (hnode-inverse n) y (hnode-changes n)) (hnode-inverse n))]
               [y (let-values ([(y* _) (change-rebase y (hnode-changes n) (hnode-inverse n))]) y*)]
               [else 'none]))
       (cond
         [(not past) (values #f (car ids))]
         [(eq? past 'none) (loop (cdr ids) #f)]
         [else
          (define-values (y* _) (pass past (reverse (hnode-pending n))))
          (if y* (loop (cdr ids) y*) (values #f 'background))])])))

;; sel, a selection where node id begins (before?) or ends, carried to the current value and then through y.
(define (carry-selection h path id before? sel y)
  (define later (for/fold ([l '()]) ([i (in-list path)] #:break (< i id)) (cons i l)))
  (map-through sel
               (append (append* (for/list ([i (in-list later)])
                                  (define n (node h i))
                                  (define pending (reverse (hnode-pending n)))
                                  (if (and (eqv? i id) (not before?)) pending (cons (hnode-changes n) pending))))
                       (list y))))

;; What Undo of a queue, or Redo, would do. ids: the edits, newest first. change: what to apply to the current value.
;; empty: edits newer than those, not undone, with nothing left to do. obstacle: the step in the way, and then no change.
(struct plan (ids change empty obstacle))

;; Given v, the current value, the change is as `plain` gives it, and one that turns out to do nothing to v is none.
;; Without it, whether there is something to undo is as change-empty? has it.
(define no-value (string->uninterned-symbol "no-value"))
(define (for-value y v)
  (cond [(or (not y) (eq? v no-value)) y]
        [else (define y* (plain y v)) (and (not (change-empty? y*)) y*)]))

(define (plan-undo h q [v no-value])
  (define path (path-of h))
  (define undone (undone-on h path))
  (define (edit? id) (and (eq? (hnode-kind (node h id)) 'edit) (not (hash-has-key? undone id))))
  (let loop ([left path] [empty '()])
    (define at (memf (lambda (id) (and (edit? id) (not (memv id empty)) (wants? q (hnode-source (node h id))))) left))
    (cond
      [(not at) #f]
      [else
       (define n (node h (car at)))
       (define ids
         (if (hnode-group n)
             (filter (lambda (id)
                       (define m (node h id))
                       (and (edit? id) (equal? (hnode-group m) (hnode-group n)) (equal? (hnode-source m) (hnode-source n))))
                     at)
             (list (car at))))
       (define-values (y0 obstacle) (goal h path (for*/fold ([out undone]) ([l (list ids empty)] [id (in-list l)]) (hash-set out id #t)) ids))
       (define y (for-value y0 v))
       (if (or y obstacle) (plan ids y empty obstacle) (loop (cdr at) (append ids empty)))])))

;; The newest 'undo that is still in force on an edit q wants, unless an edit that q wants was made since.
(define (plan-redo h q [v no-value])
  (define path (path-of h))
  (define undone (undone-on h path))
  (let loop ([left path])
    (cond
      [(null? left) #f]
      [else
       (define n (node h (car left)))
       (define wanted? (wants? q (hnode-source n)))
       (define ids (if (eq? (hnode-kind n) 'undo)
                       (filter (lambda (t) (and (hash-has-key? undone t) (hash-has-key? (history-nodes h) t))) (hnode-targets n))
                       '()))
       (cond
         [(not wanted?) (loop (cdr left))]
         [(eq? (hnode-kind n) 'edit) #f]
         [(null? ids) (loop (cdr left))]
         [else
          (define-values (y0 obstacle) (goal h path (for/fold ([out undone]) ([id (in-list ids)]) (hash-remove out id)) ids))
          (define y (for-value y0 v))
          (if (or y obstacle) (plan ids y '() obstacle) (loop (cdr left)))])])))

;; The steps below the current node that Redo of q would take to reach one with something left to do, that one last;
;; #f when there is none.
(define (steps-down h q)
  (let loop ([id (hnode-last-child (node h (history-current h)))] [far '()] [taken '()])
    (define n (and id (node h id)))
    (cond
      [(not (and n (wants? q (hnode-source n)))) #f]
      [else
       (define-values (go far*) (pass (hnode-changes n) (append (reverse (hnode-pending n)) far)))
       (cond [(not go) #f]
             [(change-empty? go) (loop (hnode-last-child n) far* (cons id taken))]
             [else (reverse (cons id taken))])])))

(define (history-undo-step h #:queue [q #f])
  (define p (plan-undo h (queue-of 'history-undo-step h q)))
  (and p (plan-change p) (car (plan-ids p))))
(define (history-redo-step h #:queue [q #f])
  (define queue (queue-of 'history-redo-step h q))
  (define down (steps-down h queue))
  (define p (and (not down) (plan-redo h queue)))
  (cond [down (last down)] [(and p (plan-change p)) (last (plan-ids p))] [else #f]))
;; Asked after every frame, by a menu bar for one, so the usual answer, that the current step is the queue's own and
;; there is something to it, walks no path.
(define (history-can-undo? h #:queue [q #f])
  (define queue (queue-of 'history-can-undo? h q))
  (or (and (own-step? h queue)
           (let*-values ([(n) (node h (history-current h))] [(go _) (pass (hnode-inverse n) (reverse (hnode-pending n)))])
             (and go (not (change-empty? go)) (not (hnode-split? n)))))
      (and (history-undo-step h #:queue queue) #t)))
(define (history-can-redo? h #:queue [q #f])
  (define queue (queue-of 'history-can-redo? h q))
  (if (and (own-step? h queue) (not (hnode-last-child (node h (history-current h)))))
      #f
      (and (history-redo-step h #:queue queue) #t)))
(define (own-step? h q)
  (define n (node h (history-current h)))
  (and (eq? (hnode-kind n) 'edit) (wants? q (hnode-source n))))
;; The step that keeps Undo of the queue from its next step, because the kind of change cannot tell the two apart:
;; its number, 'background when it is no step, or #f when nothing does.
(define (history-obstacle h #:queue [q #f])
  (define p (plan-undo h (queue-of 'history-obstacle h q)))
  (and p (plan-obstacle p)))

;; ---- recording --------------------------------------------------------------------------------------

;; Adds the step n, with the current node as its parent, and goes to it.
(define (add-step h n)
  (define cur (history-current h))
  (define c (node h cur))
  (define id (history-next h))
  (define nodes (hash-set (history-nodes h) cur (struct-copy hnode c [children (cons id (hnode-children c))] [last-child id])))
  (fold-oldest (struct-copy history h [nodes (hash-set nodes id (struct-copy hnode n [parent cur]))] [current id] [next (add1 id)]
                            [groups (if (hnode-group n) (hash-set (history-groups h) (group-key n) id) (history-groups h))])))

;; Over the limit, the oldest step becomes part of the value at the start, and the branches beside it go.
(define (fold-oldest h)
  (define root (history-root h))
  (define limit (history-limit h))
  (cond
    [(or (not limit) (<= (sub1 (history-node-count h)) limit) (eqv? root (history-current h))) h]
    [else
     (define r (node h root))
     (define next (hnode-last-child r))      ; every node on the path was last left by the next one
     (define nodes
       (let drop ([nodes (hash-remove (history-nodes h) root)] [ids (remv next (hnode-children r))])
         (for/fold ([nodes nodes]) ([id (in-list ids)])
           (drop (hash-remove nodes id) (hnode-children (hash-ref nodes id))))))
     (define n (hash-ref nodes next))
     (define groups (history-groups h))
     (fold-oldest
      (struct-copy history h [root next]
                   [groups (if (and (hnode-group n) (eqv? next (hash-ref groups (group-key n) #f))) (hash-remove groups (group-key n)) groups)]
                   [nodes (hash-set nodes next (struct-copy hnode n [parent #f] [kind #f] [changes #f] [inverse #f] [sel-before #f]
                                                            [targets '()] [pending '()]))]))]))

;; The undone steps below the current node, put on the path as done and then undone, so that what is recorded next
;; leaves them to be redone. The value stays v.
(define (lay-out h v)
  ;; its inverse is worked out from the value v*, not taken from n: only so does it say which things it puts in again
  (define (undo-of id n v*)
    (define-values (_v back) (change-apply (hnode-inverse n) v*))
    (hnode #f 'undo (hnode-inverse n) back (hnode-sel-after n) (hnode-sel-before n) (hnode-time n)
           (hnode-source n) (hnode-label n) #f #f (list id) '() #f '()))
  (let down ([h h] [v v] [laid '()])
    (define id (hnode-last-child (node h (history-current h))))
    (define settled (and id (settle h id #f v)))
    (cond
      [settled
       (define n (node settled id))
       (define-values (v* _) (change-apply (hnode-changes n) v))
       (down (struct-copy history settled [current id]) v* (cons (list id n v*) laid))]
      [else (for/fold ([h h]) ([l (in-list laid)]) (add-step h (apply undo-of l)))])))

;; Records a change of v, the current node's value. It joins the current step when that has the same source and
;; group (or, with group?, whatever its group), nothing came after it, and the kind of change can say both.
(define (history-record h c v #:source [source 'person] #:label [label #f] #:group [group #f]
                        #:selection-before [sb #f] #:selection-after [sa #f] #:time [time 0] #:group? [group? #f])
  (define cur (history-current h))
  (define n (node h cur))
  (cond
    [(change-empty? c) h]
    [(not (kept? h source)) (history-map h c)]
    [(and (eq? (hnode-kind n) 'edit) (null? (hnode-children n)) (equal? source (hnode-source n))
          (or group? (and group (equal? group (hnode-group n))))
          (join (settle h cur #t v) c v label sa time))]
    [else
     (define below (hnode-last-child n))
     (define keep-redo? (and below (not (wanted-with? h (hnode-source (node h below)) source))))
     (define-values (_v inverse) (change-apply c v))
     (if (change-empty? inverse)     ; it changed nothing, such as taking away a property that was not there
         h
         (add-step (if keep-redo? (lay-out h v) h) (hnode #f 'edit c inverse sb sa time source label group
                                                                  (and group (hash-has-key? (history-groups h) (cons source group))) '() '() #f '())))]))

;; The change y of v as change-apply gives changes, without what a composed one may carry of the changes it is made of.
(define (plain y v)
  (define-values (after back) (change-apply y v))
  (define-values (_v y*) (change-apply back after))
  y*)

;; h, or #f, with the change c of v added to the current step; #f when it cannot be.
(define (join h c v label sa time)
  (define n (and h (node h (history-current h))))
  (define changes (and n (change-compose (hnode-changes n) c)))
  (define-values (after back) (if changes (change-apply c v) (values #f #f)))
  (define joined (and back (change-compose back (hnode-inverse n) c)))
  (define inverse (and joined (plain joined after)))
  (and inverse
       (put-node h (history-current h)
                 (struct-copy hnode n [changes changes] [inverse inverse] [sel-after sa] [time time]
                              [label (or label (hnode-label n))]))))

;; ---- undo and redo ----------------------------------------------------------------------------------

;; Records that the edits ids are undone, or redone, by the change y of the value v.
(define (record-goal h kind ids y v)
  (define path (path-of h))
  (define-values (oldest newest) (values (node h (last ids)) (node h (car ids))))
  (define undo? (eq? kind 'undo))
  (define-values (_v inverse) (change-apply y v))
  (define sel
    (if undo?
        (carry-selection h path (last ids) #t (hnode-sel-before oldest) y)
        (carry-selection h path (car ids) #f (hnode-sel-after newest) y)))
  (values (add-step (if (hnode-last-child (node h (history-current h))) (lay-out h v) h)
                    (hnode #f kind y inverse #f sel (hnode-time newest) (hnode-source newest) (hnode-label newest) #f #f ids '() #f '()))
          y sel))

;; Three #f when the queue has nothing to undo (or history-obstacle says what is in the way); otherwise the history
;; with its latest step undone, the change to apply to v, the current value, and the selection to restore.
(define (history-undo h v #:queue [q #f])
  (define p (plan-undo h (queue-of 'history-undo h q) v))
  (cond
    [(not (and p (plan-change p))) (values #f #f #f)]
    [else
     (define (up h)
       (define cur (history-current h))
       (define settled (settle h cur #t v))
       (define parent (hnode-parent (node h cur)))
       (put-node (struct-copy history settled [current parent]) parent (struct-copy hnode (node settled parent) [last-child cur])))
     ;; whether the current step can wait below its parent: every queue that wants what waits there wants it too
     (define (waits? h)
       (define n (node h (history-current h)))
       (define below (hnode-last-child n))
       (or (not below) (wanted-with? h (hnode-source (node h below)) (hnode-source n))))
     ;; Those passed over are undone with it: each may do nothing only because another says the same.
     (define (undo-here h)
       (define path (path-of h))
       (record-goal h 'undo (sort (append (filter (lambda (id) (memv id path)) (plan-empty p)) (plan-ids p)) >) (plan-change p) v))
     (let loop ([h h])
       (define cur (history-current h))
       (cond
         [(and (equal? (plan-ids p) (list cur)) (waits? h))
          (define h2 (up h))
          (define n (node h2 cur))
          (values h2 (hnode-inverse n) (hnode-sel-before n))]
         ;; (one of a group may have something to do by itself, though the group has not)
         [(and (memv cur (plan-empty p)) (waits? h) (up h))
          => (lambda (h2) (if (change-empty? (hnode-inverse (node h2 cur))) (loop h2) (undo-here h)))]
         [else (undo-here h)]))]))

;; Three #f when the queue has nothing to redo; otherwise the history with its last undone step done again (or with
;; the step to child, a child of the current node, done), the change to apply to v, the current value, and the
;; selection to restore.
(define (history-redo h v [child #f] #:queue [q #f])
  (define queue (queue-of 'history-redo h q))
  (define (down h id)
    (define settled (or (settle h id #f v)
                        (raise-arguments-error 'history-redo "the step cannot be told from what changed since" "child" id)))
    (define cur (history-current h))
    (put-node (struct-copy history settled [current id]) cur (struct-copy hnode (node settled cur) [last-child id])))
  (define (result h) (let ([n (node h (history-current h))]) (values h (hnode-changes n) (hnode-sel-after n))))
  (cond
    [child
     (unless (memv child (hnode-children (node h (history-current h))))
       (raise-argument-error 'history-redo "a child of the current step" child))
     (result (down h child))]
    [(steps-down h queue) => (lambda (ids) (result (for/fold ([h h]) ([id (in-list ids)]) (down h id))))]
    [else
     (define p (plan-redo h queue v))
     (if (and p (plan-change p)) (record-goal h 'redo (plan-ids p) (plan-change p) v) (values #f #f #f))]))
