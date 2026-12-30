#lang racket/base
;; Undo: a tree of steps, and queues over it (docs/DESIGN.md section 11, "Undo by source"). Undo applies the inverse
;; of the last change; an edit made after an undo starts a new branch instead of discarding the undone one.
;;
;; There is one record for a value, however many sources change it. A step carries its source, any value the caller
;; compares with equal?, and may name an author beside it, which is only told. An undo queue is a name and a test on the source: it holds no state, so there may be any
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
;; Each pending change is held with its reverse, as a step is: a kind of change needs both to pass it exactly.
;;
;; What Undo and Redo of a queue would do is a plan, and a menu bar asks for it after every frame. Working one out walks
;; the path, so a history remembers the plans it was asked for, and a step of another source or a change in the
;; background rebases them past itself: that is one more turn of the pass that made them. Everything else forgets them.
;;
;; Any step may be undone, not only a queue's latest (history-undo-at). Which later steps build on it is found and not
;; stored, in one pass over them (footprint): what takes the step back is carried along, each later step is asked whether
;; it builds on that (change-depends?), and one that does is taken back too, so that what builds on it is found as well.
;; What the change that comes out does is then all of it undone. Only what a program declares (#:relies-on) is stored.
;;
;; What a program gives is checked by the contracts here. state.rkt records every keystroke and asks after every frame, with
;; values of its own making, so it takes the same functions without them from the submodule `unchecked`.
(require racket/contract/base racket/list racket/match racket/stream "change.rkt")
(define step/c exact-nonnegative-integer?)          ; a node's number
(define (in-queue/c q) (or (not q) (undo-queue? q)))
(define dependents/c (or/c 'with 'only 'refuse))
(define obstacle/c (or/c step/c 'background #f))
(provide undo-queue undo-queue? undo-queue-name     ; a structure, whose guard checks what it is made of
         history? history-moment? undo-plan?
         (contract-out
          [person-queue undo-queue?]
          [make-history (->* () (#:queues (listof undo-queue?) #:limit (or/c exact-positive-integer? #f)) history?)]
          [empty-history history?]
          [history-queues (-> history? (listof undo-queue?))]
          [history-limit (-> history? (or/c exact-positive-integer? #f))]
          [history-record (->* (history? change? any/c)
                               (#:source any/c #:author any/c #:label any/c #:group any/c #:selection-before any/c #:selection-after any/c #:time real?
                                #:group? any/c #:relies-on (listof step/c))
                               history?)]
          [history-map (-> history? change? any/c history?)]
          [history-undo (->* (history? any/c) (#:queue in-queue/c) (values (or/c history? #f) (or/c change? #f) any/c))]
          [history-redo (->* (history? any/c) ((or/c step/c #f) #:queue in-queue/c) (values (or/c history? #f) (or/c change? #f) any/c))]
          [history-can-undo? (->* (history?) (#:queue in-queue/c) boolean?)]
          [history-can-redo? (->* (history?) (#:queue in-queue/c) boolean?)]
          [history-undo-step (->* (history?) (#:queue in-queue/c) (or/c step/c #f))]
          [history-redo-step (->* (history?) (#:queue in-queue/c) (or/c step/c #f))]
          [history-obstacle (->* (history?) (#:queue in-queue/c) obstacle/c)]
          [history-current (-> history? step/c)]
          [history-children (->* (history?) (step/c) (listof step/c))]
          [history-node-time (->* (history?) (step/c) real?)]
          [history-node-source (->* (history?) (step/c) any/c)]
          [history-node-author (->* (history?) (step/c) any/c)]
          [history-node-label (->* (history?) (step/c) any/c)]
          [history-node-undoes (->* (history?) (step/c) (listof step/c))]
          [history-node-relies-on (->* (history?) (step/c) (listof step/c))]
          [history-node-count (-> history? exact-positive-integer?)]
          [history-steps (->* (history?) (#:queue in-queue/c #:undone? any/c) (listof step/c))]
          [history-undo-plan (->* (history? any/c step/c) (#:dependents dependents/c) (or/c undo-plan? #f))]
          [history-undo-at (->* (history? any/c step/c) (#:dependents dependents/c #:source any/c)
                                (values (or/c history? #f) (or/c change? #f) any/c))]
          [undo-plan-steps (-> undo-plan? (listof step/c))]
          [undo-plan-dependents (-> undo-plan? (listof step/c))]
          [undo-plan-change (-> undo-plan? (or/c change? #f))]
          [undo-plan-obstacle (-> undo-plan? obstacle/c)]
          [history-path (-> history? (listof step/c))]
          [history-past (-> history? any/c stream?)]
          ;; without its constructor, so that it can have more fields one day; state-past makes some of these
          [history-moment-step (-> history-moment? step/c)]
          [history-moment-value (-> history-moment? any/c)]
          [history-moment-back (-> history-moment? (or/c change? #f))]))
(module+ unchecked
  (provide person-queue make-history empty-history history-record history-map history-undo history-redo history-undo-plan history-undo-at
           history-past history-moment-value history-moment-with-value))

(struct undo-queue (name wants?)
  #:guard (lambda (name wants? who)
            (unless (symbol? name) (raise-argument-error who "symbol?" name))
            (unless (and (procedure? wants?) (procedure-arity-includes? wants? 1))
              (raise-argument-error who "(-> any/c any/c)" wants?))
            (values name wants?)))
(define person-queue (undo-queue 'person (lambda (source) (eq? source 'person))))

;; kind: 'edit, 'undo or 'redo, and #f for the root. targets: the edits an 'undo or a 'redo is about.
;; split?: whether other nodes have its source and group.
;; pending: what the background did at the step's end nearer the current node, a list of held, newest first.
;; relies-on: the steps that the program which made this one said it relied on.
(struct hnode (parent kind changes inverse sel-before sel-after time source author label group split? targets children last-child pending relies-on)
  #:transparent)
;; groups: the newest node of each source and group, so that a step whose group is spread over several nodes is known.
;; memo: the plans known for it.
(struct history (nodes current next root queues limit groups memo) #:transparent)
;; A change and the one that takes it back, #f where that is no longer known. count: how
;; many changes it is composed of.
(struct held (change back count) #:transparent)
;; What Undo of a queue, or Redo, would do. ids: the edits, newest first. change: what to apply to the current value.
;; empty: edits newer than those, not undone, with nothing left to do. obstacle: the step in the way, and then no change.
(struct plan (ids change empty obstacle) #:transparent)
;; undos, redos: a queue -> its plan, or #f for nothing to do; a queue that is not there has not been asked for. Only a
;; cache, so it is mutable, and no two histories differ by it.
(struct memo ([undos #:mutable] [redos #:mutable])
  #:property prop:equal+hash (list (lambda (a b rec) #t) (lambda (a rec) 1) (lambda (a rec) 1)))
(define (with-plans h [undos (hasheq)] [redos (hasheq)]) (struct-copy history h [memo (memo undos redos)]))
(define (group-key n) (cons (hnode-source n) (hnode-group n)))

(define (make-history #:queues [queues (list person-queue)] #:limit [limit 10000])
  (unless (and (pair? queues) (list? queues) (andmap undo-queue? queues))
    (raise-argument-error 'make-history "a non-empty list of undo queues" queues))
  (when (check-duplicates queues eq? #:key undo-queue-name)
    (raise-arguments-error 'make-history "two queues have one name" "queues" (map undo-queue-name queues)))
  (unless (or (not limit) (exact-positive-integer? limit)) (raise-argument-error 'make-history "(or/c exact-positive-integer? #f)" limit))
  (history (hasheqv 0 (hnode #f #f #f #f #f #f 0 #f #f #f #f #f '() '() #f '() '())) 0 1 0 queues limit (hash) (memo (hasheq) (hasheq))))
(define empty-history (make-history))

(define (node h id) (hash-ref (history-nodes h) id))
(define (public-node who h id)
  (hash-ref (history-nodes h) id (lambda () (raise-arguments-error who "the history has no such node" "node" id))))
(define (put-node h id n) (struct-copy history h [nodes (hash-set (history-nodes h) id n)]))
(define (history-node-count h) (hash-count (history-nodes h)))
(define (history-children h [id (history-current h)]) (reverse (hnode-children (public-node 'history-children h id))))
(define (history-node-time h [id (history-current h)]) (hnode-time (public-node 'history-node-time h id)))
;; Who did it, where the program told more than the source: by the source the undo queues choose, and by the author they don't
(define (history-node-author h [id (history-current h)]) (hnode-author (public-node 'history-node-author h id)))
(define (history-node-source h [id (history-current h)]) (hnode-source (public-node 'history-node-source h id)))
(define (history-node-label h [id (history-current h)]) (hnode-label (public-node 'history-node-label h id)))
(define (history-node-undoes h [id (history-current h)])
  (define n (public-node 'history-node-undoes h id))
  (if (eq? (hnode-kind n) 'undo) (hnode-targets n) '()))

;; The edits on the path, newest first: those that q wants, and with undone? also those that are undone.
(define (history-steps h #:queue [q #f] #:undone? [undone? #f])
  (define queue (and q (queue-of 'history-steps h q)))
  (define path (path-of h))
  (define undone (if undone? (hasheqv) (undone-on h path)))
  (for*/list ([id (in-list path)] [n (in-value (node h id))]
              #:when (and (eq? (hnode-kind n) 'edit) (not (hash-has-key? undone id)) (or (not queue) (wants? queue (hnode-source n)))))
    id))
(define (history-node-relies-on h [id (history-current h)]) (hnode-relies-on (public-node 'history-node-relies-on h id)))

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

;; pending, newest first, with o after it. Two become one where that loses nothing (change-joins?), such as what a program
;; types; but only two of like size, so that however many there have been, a change is composed with few of them and few
;; are left. So that a program may edit all day, of twice `most-pending` the older half becomes one in any case; without
;; its reverse, for that would have to hold all it is made of. It is then passed as well as it can be.
(define most-pending 100)
(define (pend pending o)
  (match pending
    [(list* (held c0 (? values back0) n0) older)
     #:when (and (<= n0 (held-count o)) (held-back o) (change-joins? c0 (held-change o)) (change-joins? (held-back o) back0))
     (define c (change-compose c0 (held-change o)))
     (define back (change-compose (held-back o) back0 (held-change o)))
     (cond [(not (and c back)) (cons o pending)]
           [(and (change-empty? c) (change-empty? back)) older]
           [else (pend older (held c back (+ n0 (held-count o))))])]
    [_ (define all (cons o pending))
       (define-values (newer older) (if (>= (length all) (* 2 most-pending)) (split-at all most-pending) (values all '())))
       ;; the oldest, which may be long, is composed last
       (define c (and (pair? older)
                      (for/fold ([c (held-change (car older))]) ([o (in-list (cdr older))]) (and c (change-compose (held-change o) c)))))
       (if c (append newer (list (held c #f (for/sum ([o (in-list older)]) (held-count o))))) all)]))

;; id's value changed by what os hold, oldest first: the steps that meet there hold them, but for the step to `except`.
(define (hold h id os except)
  (define n (node h id))
  (for/fold ([h h]) ([step (in-list (if (hnode-parent n) (cons id (hnode-children n)) (hnode-children n)))]
                     #:unless (eqv? step except))
    (define s (node h step))
    (put-node h step (struct-copy hnode s [pending (foldl (lambda (o p) (pend p o)) (hnode-pending s) os)]))))

;; The history after v, the current node's value, was changed by c, which is no step and is never undone.
(define (history-map h c v)
  (cond
    [(change-empty? c) h]
    [else
     (define-values (v* back) (change-apply c v))
     (cond
       [(change-empty? back) h]     ; it changed nothing, as in history-record
       [else
        (define h2 (hold h (history-current h) (list (held c back 1)) #f))
        (define (carry known again) (carry-plans h2 known (held c back 1) v* 'background (lambda (q) #f) again))
        (with-plans h2 (carry (memo-undos (history-memo h)) plan-undo) (carry (memo-redos (history-memo h)) plan-redo))])]))

;; c, moved past what os hold, oldest first, and each of those changes as it is after c; #f and #f when that cannot be
;; done.
(define (pass c os)
  (let loop ([c c] [os os] [far '()])
    (cond [(null? os) (values c (reverse far))]
          [else (define-values (c* o*) (change-rebase c (held-change (car os)) (held-back (car os))))
                (if c* (loop c* (cdr os) (cons o* far)) (values #f #f))])))

(define (map-through sel cs) (for/fold ([sel sel]) ([c (in-list cs)]) (and sel (change-map-selection c sel))))

;; The history with nothing pending on the step to node id, or #f when what is pending cannot be told from it.
;; up?: the current node is id, else its parent; v is its value.
(define (settle h id up? v)
  (define n (node h id))
  (define pending (hnode-pending n))
  (define-values (go back far) (if (null? pending) (values #f #f '()) (pass-values (if up? (hnode-inverse n) (hnode-changes n)) pending v)))
  (cond
    [(null? pending) h]
    [(not go) #f]
    [else
     (define-values (near far-changes) (values (map held-change (reverse pending)) (map held-change far)))
     (define n2 (struct-copy hnode n [pending '()]
                             [changes (if up? back go)] [inverse (if up? go back)]
                             [sel-before (map-through (hnode-sel-before n) (if up? far-changes near))]
                             [sel-after (map-through (hnode-sel-after n) (if up? near far-changes))]))
     (hold (put-node h id n2) (if up? (hnode-parent n) id) (filter (lambda (o) (not (change-empty? (held-change o)))) far) id)]))

;; The step c moved past what is pending, newest first, which led to the value v; its reverse; and what is pending as it
;; is after c, oldest first. Only from the values are the reverses known. Three #f when it cannot be done.
(define (pass-values c pending v)
  ;; each change with the value it gave, oldest first, #f before one whose reverse is not known; and the value at first
  (define-values (os start)
    (for/fold ([os '()] [v v]) ([o (in-list pending)])
      (values (cons (cons o v) os) (and v (held-back o) (value-after (held-back o) v)))))
  ;; across: the value c gives of the one it has come to
  (let loop ([c c] [back #f] [os os] [across (and start (value-after c start))] [far '()])
    (match os
      ['() (values c back (reverse far))]
      [(cons (cons o v) later)
       (define-values (passed o*) (change-rebase c (held-change o) (held-back o)))
       (define o-back (and passed across (let-values ([(_v b) (change-apply o* across)]) b)))
       (cond
         [(not passed) (values #f #f #f)]
         [v (define-values (across* back) (change-apply passed v))
            ;; without what it may carry of the changes it was made from
            (define-values (_v c*) (change-apply back across*))
            (loop c* back later across* (cons (held o* o-back (held-count o)) far))]
         [else (loop passed #f later #f (cons (held o* o-back (held-count o)) far))])])))
(define (value-after c v) (let-values ([(v* _) (change-apply c v)]) v*))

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
;; the path taken back; it may be one that does nothing. ids: the edits this is about, in `out` or no longer.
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
      [(null? ids) (values y #f)]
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
                                  (define pending (map held-change (reverse (hnode-pending n))))
                                  (if (and (eqv? i id) (not before?)) pending (cons (hnode-changes n) pending))))
                       (list y))))

;; Given v, the current value, the change is as `plain` gives it, and one that turns out to do nothing to v is none.
;; Without it, whether there is something to undo is as change-empty? has it.
(define no-value (string->uninterned-symbol "no-value"))
(define (for-value y v)
  (cond [(not y) #f]
        [(eq? v no-value) (and (not (change-empty? y)) y)]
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

;; The plans in `known` after the current value was changed by what o holds to v, the current value of h: by the step
;; `where`, or by the background. forget?: whether the change is a step of the queue's own. again: works a plan out.
(define (carry-plans h known o v where forget? again)
  (for/hasheq ([(q p) (in-hash known)]
               #:unless (forget? q)
               #:when (or (not p) (andmap (lambda (id) (hash-has-key? (history-nodes h) id)) (plan-ids p))))
    (values q
            (cond
              [(or (not p) (plan-obstacle p)) p]
              [else
               (define-values (y _) (change-rebase (plan-change p) (held-change o) (held-back o)))
               (cond [(not y) (struct-copy plan p [change #f] [obstacle where])]
                     [(for-value y v) => (lambda (y) (struct-copy plan p [change y]))]
                     [else (again h q v)])]))))

;; ---- any step, with those that build on it -----------------------------------------------------------

;; What undoing a step comes to. steps: the edits that go, newest first: the step, with the rest of its group, and,
;; unless only those are to go, the ones that build on them. dependents: those that build on them, newest first, also
;; where they stay. change: what to apply to the current value, #f when it is not to be done: with dependents, and none
;; may go; or with an obstacle, as history-obstacle says it.
(struct undo-plan (steps dependents change obstacle) #:transparent)

;; The edits of id's group that `edit?` holds for, on the path; id itself without a group.
(define (group-of h path id edit?)
  (define n (node h id))
  (if (and (hnode-group n) (or (hnode-split? n) (not (eqv? id (hash-ref (history-groups h) (group-key n) #f)))))
      (filter (lambda (i) (let ([m (node h i)]) (and (edit? i) (equal? (hnode-group m) (hnode-group n)) (equal? (hnode-source m) (hnode-source n))))) path)
      (list id)))

;; The live edits that build on ids, newest first; the change that undoes ids and those, when the pass gives it (when
;; nothing on its way is undone), else #f; and the obstacle in the way of the pass, or #f. live?: whether an edit stands.
(define (footprint h path ids live?)
  (define from-oldest (let ([oldest (apply min ids)]) (for/fold ([l '()]) ([id (in-list path)] #:break (< id oldest)) (cons id l))))
  (define (depends? n y relies?) (or relies? (change-depends? (hnode-changes n) y)))
  ;; gone: the edits taken back on the way, an undone one too, for what puts it back must not count
  (let loop ([left from-oldest] [y #f] [gone (for/hasheqv ([id (in-list ids)]) (values id #t))] [found '()] [whole? #t])
    (cond
      [(null? left) (values found (and whole? y) #f)]
      [else
       (define id (car left))
       (define n (node h id))
       (define edit? (eq? (hnode-kind n) 'edit))
       (define (gone? i) (hash-has-key? gone i))
       (define known? (if edit? (gone? id) (ormap gone? (hnode-targets n))))
       ;; one that y cannot be told apart from builds on it
       (define passed
         (and y (not known?) (not (and edit? (depends? n y (ormap gone? (hnode-relies-on n)))))
              (let-values ([(y* _) (change-rebase y (hnode-changes n) (hnode-inverse n))]) y*)))
       (define past
         (cond [passed passed]
               [y (change-compose (hnode-inverse n) y (hnode-changes n))]
               [else (hnode-inverse n)]))
       (define new? (and edit? (not known?) (not passed)))
       (define found* (if (and new? (live? id)) (cons id found) found))
       (define-values (y* _) (if past (pass past (reverse (hnode-pending n))) (values #f #f)))
       (if y*
           (loop (cdr left) y* (if new? (hash-set gone id #t) gone) found* (and whole? edit? (live? id)))
           (values found* #f (if past 'background id)))])))

;; What undoing the step id comes to, or #f when it is no edit on the path or is undone. dependents: 'with undoes also
;; what builds on it, 'only leaves that, and 'refuse does nothing when there is any.
(define (plan-at who h v id dependents)
  (public-node who h id)
  (unless (memq dependents '(with only refuse)) (raise-argument-error who "(or/c 'with 'only 'refuse)" dependents))
  (define path (path-of h))
  (define undone (undone-on h path))
  (define (live? id) (and (eq? (hnode-kind (node h id)) 'edit) (not (hash-has-key? undone id))))
  (cond
    [(not (and (memv id path) (live? id))) #f]
    [else
     (define step (group-of h path id live?))
     (define (group-too ids) (sort (remove-duplicates (append-map (lambda (id) (group-of h path id live?)) ids)) >))
     ;; what is undone with a dependent, as one of its group, may have dependents too
     (define-values (found y0 stuck)
       (let loop ([ids step])
         (define-values (found y stuck) (footprint h path ids live?))
         (define all (group-too (append ids found)))
         (if (or stuck (= (length all) (+ (length ids) (length found))))
             (values (remove* step all) y stuck)
             (loop all))))
     (define steps (if (eq? dependents 'with) (group-too (append step found)) step))
     (define-values (y obstacle)
       (cond [(and (eq? dependents 'refuse) (pair? found)) (values #f #f)]
             [(and y0 (or (null? found) (eq? dependents 'with))) (values y0 #f)]
             [(and stuck (not (eq? dependents 'only))) (values #f stuck)]
             [else (goal h path (for/fold ([out undone]) ([id (in-list steps)]) (hash-set out id #t)) steps)]))
     (undo-plan steps found (and y (plain y v)) obstacle)]))
(define (history-undo-plan h v id #:dependents [dependents 'refuse]) (plan-at 'history-undo-plan h v id dependents))

;; As history-undo, for the step id: three #f when there is nothing to undo or the plan has no change. The change may be
;; one that does nothing, when others have since taken out all the step did; the step is undone all the same. source: who
;; undoes it, for that is whose Redo gives it back.
(define (history-undo-at h v id #:dependents [dependents 'refuse] #:source [source (hnode-source (public-node 'history-undo-at h id))])
  (define p (plan-at 'history-undo-at h v id dependents))
  (cond [(and p (undo-plan-change p))
         (record-goal h 'undo (undo-plan-steps p) (undo-plan-change p) v #:source source #:label (hnode-label (node h id)))]
        [else (values #f #f #f)]))

;; What h knows for q, worked out the first time.
(define (known-plan h q known remember! work-out)
  (define m (history-memo h))
  (hash-ref (known m) q (lambda () (let ([p (work-out)]) (remember! m (hash-set (known m) q p)) p))))
(define (known-undo h q)
  (known-plan h q memo-undos set-memo-undos! (lambda () (or (own-plan h q) (plan-undo h q)))))
(define (known-redo h q) (known-plan h q memo-redos set-memo-redos! (lambda () (plan-redo h q))))
;; The usual plan, to take back the current step, for which no path is walked; #f when it is another.
(define (own-plan h q)
  (define cur (history-current h))
  (define n (node h cur))
  (define-values (go _) (if (and (own-step? h q) (not (hnode-split? n))) (pass (hnode-inverse n) (reverse (hnode-pending n))) (values #f #f)))
  (and go (not (change-empty? go)) (plan (list cur) go '() #f)))

;; The steps below the current node that Redo of q would take to reach one with something left to do, that one last;
;; #f when there is none. Without v, the current value, whether there is something is as change-empty? has it.
(define (steps-down h q [v no-value])
  (define (next h) (let ([id (hnode-last-child (node h (history-current h)))]) (and id (wants? q (hnode-source (node h id))) id)))
  (define (from-value)
    (let loop ([h h] [v v] [taken '()])
      (define id (next h))
      (define settled (and id (settle h id #f v)))
      (cond [(not settled) #f]
            [(change-empty? (hnode-changes (node settled id)))
             (loop (struct-copy history settled [current id]) (value-after (hnode-changes (node settled id)) v) (cons id taken))]
            [else (reverse (cons id taken))])))
  (define (estimated)
    (let loop ([id (next h)] [far '()] [taken '()])
      (define n (and id (node h id)))
      (define-values (go far*) (if n (pass (hnode-changes n) (append (reverse (hnode-pending n)) far)) (values #f #f)))
      (cond [(not go) #f]
            [(change-empty? go) (loop (next (struct-copy history h [current id])) (map (lambda (c) (held c #f 1)) far*) (cons id taken))]
            [else (reverse (cons id taken))])))
  (if (eq? v no-value) (estimated) (from-value)))

(define (history-undo-step h #:queue [q #f])
  (define p (known-undo h (queue-of 'history-undo-step h q)))
  (and p (plan-change p) (car (plan-ids p))))
(define (history-redo-step h #:queue [q #f])
  (define queue (queue-of 'history-redo-step h q))
  (define down (steps-down h queue))
  (define p (and (not down) (known-redo h queue)))
  (cond [down (last down)] [(and p (plan-change p)) (last (plan-ids p))] [else #f]))
;; Asked after every frame, by a menu bar for one.
(define (history-can-undo? h #:queue [q #f])
  (define p (known-undo h (queue-of 'history-can-undo? h q)))
  (and p (plan-change p) #t))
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
  (define p (known-undo h (queue-of 'history-obstacle h q)))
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
                                                            [targets '()] [pending '()] [relies-on '()]))]))]))

;; The undone steps below the current node, put on the path as done and then undone, so that what is recorded next
;; leaves them to be redone. The value stays v.
(define (lay-out h v)
  ;; its inverse is worked out from the value v*, not taken from n: only so does it say which things it puts in again
  (define (undo-of id n v*)
    (define-values (_v back) (change-apply (hnode-inverse n) v*))
    (hnode #f 'undo (hnode-inverse n) back (hnode-sel-after n) (hnode-sel-before n) (hnode-time n)
           (hnode-source n) (hnode-author n) (hnode-label n) #f #f (list id) '() #f '() '()))
  (let down ([h h] [v v] [laid '()])
    (define id (hnode-last-child (node h (history-current h))))
    (define settled (and id (settle h id #f v)))
    (cond
      [settled
       (define n (node settled id))
       (define-values (v* _) (change-apply (hnode-changes n) v))
       (down (struct-copy history settled [current id]) v* (cons (list id n v*) laid))]
      [else (for/fold ([h h]) ([l (in-list laid)]) (add-step h (apply undo-of l)))])))

;; Records a change of v, the current node's value. It joins the current step when that has the same source, author and
;; group (or, with group?, whatever its group), nothing came after it, and the kind of change can say both. relies-on:
;; the steps it is to go with, though the change does not show it.
(define (history-record h c v #:source [source 'person] #:author [author #f] #:label [label #f] #:group [group #f]
                        #:selection-before [sb #f] #:selection-after [sa #f] #:time [time 0] #:group? [group? #f]
                        #:relies-on [relies-on '()])
  (unless (list? relies-on) (raise-argument-error 'history-record "a list of steps" relies-on))
  (for ([id (in-list relies-on)]) (public-node 'history-record h id))
  (define cur (history-current h))
  (define n (node h cur))
  (cond
    [(change-empty? c) h]
    [(not (kept? h source)) (history-map h c v)]
    [else
     (define-values (v* inverse) (change-apply c v))
     ;; h2, h with the step, and what it knows: the plans of the queues that do not want the source, and that a queue which
     ;; does would take back the step just made. laid?: whether undone steps went on the path as well.
     (define (recorded h2 laid?)
       (define id (history-current h2))
       (define last-step (node h2 id))
       (define (own? q) (wants? q source))
       (define (carry known again) (if laid? (hasheq) (carry-plans h2 known (held c inverse 1) v* id own? again)))
       (define-values (undos redos)
         (for/fold ([undos (carry (memo-undos (history-memo h)) plan-undo)] [redos (carry (memo-redos (history-memo h)) plan-redo)])
                   ([q (in-list (history-queues h))] #:when (own? q))
           (values (if (or (hnode-split? last-step) (change-empty? (hnode-inverse last-step)))
                       undos
                       (hash-set undos q (plan (list id) (hnode-inverse last-step) '() #f)))
                   (hash-set redos q #f))))
       (with-plans h2 undos redos))
     (define below (hnode-last-child n))
     (define keep-redo? (and below (not (wanted-with? h (hnode-source (node h below)) source))))
     (cond
       [(change-empty? inverse) h]     ; it changed nothing, such as taking away a property that was not there
       [(and (eq? (hnode-kind n) 'edit) (null? (hnode-children n)) (equal? source (hnode-source n)) (equal? author (hnode-author n))
             (or group? (and group (equal? group (hnode-group n))))
             (join (settle h cur #t v) c v label sa time (remv cur relies-on)))
        => (lambda (h2) (recorded h2 #f))]
       [else
        (recorded (add-step (if keep-redo? (lay-out h v) h)
                            (hnode #f 'edit c inverse sb sa time source author label group
                                   (and group (hash-has-key? (history-groups h) (cons source group))) '() '() #f '() relies-on))
                  keep-redo?)])]))

;; The change y of v as change-apply gives changes, without what a composed one may carry of the changes it is made of.
(define (plain y v) (let-values ([(y* _back) (both-ways y v)]) y*))
;; y so, and the change that takes it back.
(define (both-ways y v)
  (define-values (after back) (change-apply y v))
  (define-values (_v y*) (change-apply back after))
  (values (change-named-as y* y) back))

;; h, or #f, with the change c of v added to the current step; #f when it cannot be.
(define (join h c v label sa time relies-on)
  (define n (and h (node h (history-current h))))
  (define changes (and n (change-compose (hnode-changes n) c)))
  (define-values (after back) (if changes (change-apply c v) (values #f #f)))
  (define joined (and back (change-compose back (hnode-inverse n) c)))
  (define-values (inverse forth) (if joined (both-ways joined after) (values #f #f)))
  (and inverse
       (put-node h (history-current h)
                 (struct-copy hnode n [changes (change-completed changes forth)] [inverse inverse] [sel-after sa] [time time]
                              [label (or label (hnode-label n))]
                              [relies-on (remove-duplicates (append (hnode-relies-on n) relies-on))]))))

;; ---- undo and redo ----------------------------------------------------------------------------------

;; Records that the edits ids are undone, or redone, by the change y of the value v.
(define (record-goal h kind ids y v #:source [source (hnode-source (node h (car ids)))] #:label [label (hnode-label (node h (car ids)))])
  (define path (path-of h))
  (define-values (oldest newest) (values (node h (last ids)) (node h (car ids))))
  (define undo? (eq? kind 'undo))
  (define-values (_v inverse) (change-apply y v))
  (define sel
    (if undo?
        (carry-selection h path (last ids) #t (hnode-sel-before oldest) y)
        (carry-selection h path (car ids) #f (hnode-sel-after newest) y)))
  (values (with-plans (add-step (if (hnode-last-child (node h (history-current h))) (lay-out h v) h)
                                (hnode #f kind y inverse #f sel (hnode-time newest) source (hnode-author newest) label #f #f ids '() #f '() '())))
          y sel))

;; Three #f when the queue has nothing to undo (or history-obstacle says what is in the way); otherwise the history
;; with its latest step undone, the change to apply to v, the current value, and the selection to restore.
(define (history-undo h v #:queue [q #f])
  (define queue (queue-of 'history-undo h q))
  (define known (known-undo h queue))
  (define change (and known (for-value (plan-change known) v)))
  (define p (cond [change (struct-copy plan known [change change])]
                  [(and known (not (plan-obstacle known))) (plan-undo h queue v)]     ; that it does nothing was not known
                  [else known]))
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
          (values (with-plans h2) (hnode-inverse n) (hnode-sel-before n))]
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
  (define (result h) (let ([n (node h (history-current h))]) (values (with-plans h) (hnode-changes n) (hnode-sel-after n))))
  (cond
    [child
     (unless (memv child (hnode-children (node h (history-current h))))
       (raise-argument-error 'history-redo "a child of the current step" child))
     (result (down h child))]
    [(steps-down h queue v) => (lambda (ids) (result (for/fold ([h h]) ([id (in-list ids)]) (down h id))))]
    [else
     (define known (known-redo h queue))
     (define change (and known (for-value (plan-change known) v)))
     (define p (cond [change (struct-copy plan known [change change])]
                     [(and known (not (plan-obstacle known))) (plan-redo h queue v)]
                     [else known]))
     (if (and p (plan-change p)) (record-goal h 'redo (plan-ids p) (plan-change p) v) (values #f #f #f))]))

;; ---- looking back -----------------------------------------------------------------------------------

;; The nodes that led to the current value, newest first, recorded undos and redos too, and the start last.
(define (history-path h) (append (path-of h) (list (history-root h))))

;; A value on the way to the current one. step: the node it came with. back: the change that takes that step back from
;; it, #f at the start.
(struct history-moment (step value back) #:transparent)
(define (history-moment-with-value m value) (struct-copy history-moment m [value value]))
;; The moments of history-path, v, the current value, first: a stream, so a value is worked out when it is looked at, from
;; the one after it, and then kept. What the background did is in all of them. It ends early at a step that the
;; kind of change cannot tell from what the background did since.
(define (history-past h v)
  (define id (history-current h))
  (define parent (hnode-parent (node h id)))
  (define settled (and parent (settle h id #t v)))
  (cond
    [settled
     (define back (hnode-inverse (node settled id)))
     (stream-cons (history-moment id v back) (history-past (struct-copy history settled [current parent]) (value-after back v)))]
    [else (stream (history-moment id v #f))]))

;; For the tests: h as if no plan had been asked for.
(module+ private
  (provide without-plans waiting)
  ;; how many changes in the background wait at the current step
  (define (waiting h) (length (hnode-pending (node h (history-current h)))))
  (define (without-plans h) (with-plans h)))
