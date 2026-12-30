#lang racket/base
;; What the demos of old ideas keep: things with an identity that never changes, facts that somebody proposed or confirmed, and
;; every step that led to what there is now, with who made it. It is one immutable value, and it knows no window and no file.
;;
;; A two-way link is a fact whose object is another thing: ask for it from either end. A link beside a text also has the
;; passages that it stands on, and they move with the text as it is edited; nothing of it is in the text itself.
;;
;; What there is now follows from the steps alone. A step changes single fields, so that two copies of a store that were changed
;; apart can be put together again: two people collide only where they changed the same field of the same thing.
(require racket/contract/base racket/list racket/match racket/random racket/string file/sha1)
(provide
 (contract-out
  [struct thing ([id id/c] [kind symbol?] [fields fields/c])]
  [struct ref ([id id/c])]
  [struct passage ([field symbol?] [start exact-nonnegative-integer?] [end exact-nonnegative-integer?] [words string?])]
  [struct fact ([id id/c] [subject id/c] [relation symbol?] [object object/c] [state state/c] [why string?] [author string?] [places (listof passage?)])]
  [struct change ([id id/c] [field symbol?] [before value/c] [after value/c])]
  [struct step ([id id/c] [copy string?] [number exact-positive-integer?] [seen (hash/c string? exact-positive-integer? #:immutable #t)] [label string?] [author string?] [time exact-integer?]
                [changes (listof change?)] [role (or/c 'change 'undo 'redo)] [undoes (or/c #f id/c)] [group any/c])]
  [store? (-> any/c boolean?)]
  [empty-store (-> store?)]
  [store-from-steps (-> (listof step?) store?)]                              ; the oldest first
  [store-steps (-> store? (listof step?))]                                   ; the newest first
  [store-copy (-> store? string?)]
  [store-fork (-> store? store?)]
  [store-same? (-> store? store? boolean?)]
  ;; ---- asking
  [store-value (-> store? id/c symbol? value/c)]
  [store-thing (-> store? any/c (or/c #f thing?))]
  [store-fact (-> store? any/c (or/c #f fact?))]
  [store-things (->* (store?) ((or/c #f symbol? (listof symbol?))) (listof thing?))]
  [thing-field (->* (thing? symbol?) (any/c) any/c)]
  [store-facts (->* (store?) (#:from (or/c #f id/c) #:to (or/c #f id/c) #:relation (or/c #f symbol?) #:states (listof state/c)) (listof fact?))]
  [fact-target (-> store? fact? (or/c #f thing?))]
  [fact-id-of (-> id/c symbol? object/c id/c)]
  [store-triples (-> store? (listof (list/c id/c symbol? any/c)))]
  ;; ---- changing: all of it happens in store-change, which makes one step of it
  [store-change (->* (store? string? (-> store? store?)) (#:author string? #:group any/c) store?)]
  [add-thing (-> store? symbol? fields/c (values store? id/c))]
  [set-field (-> store? id/c symbol? plain/c store?)]
  [add-fact (->* (store? id/c symbol? object/c) (#:state state/c #:why string? #:author string? #:places (listof passage?)) (values store? id/c))]
  [set-fact-state (-> store? id/c state/c store?)]
  [remove-entry (-> store? id/c store?)]
  [store-settle (->* (store? string? id/c symbol? value/c) (#:author string?) store?)]
  ;; ---- going back
  [store-next-undo (-> store? (or/c #f step?))]
  [store-next-redo (-> store? (or/c #f step?))]
  [store-undo (->* (store?) (#:author string?) store?)]
  [store-redo (->* (store?) (#:author string?) store?)]
  [step-standing? (-> store? step? boolean?)]
  [store-take-back (->* (store? id/c) (#:author string?) (or/c store? string?))]
  [current-clock (parameter/c (-> exact-integer?))])
 id/c plain/c object/c fields/c state/c value/c)

(struct thing (id kind fields) #:transparent)
(struct ref (id) #:transparent)
(struct passage (field start end words) #:transparent)
(struct fact (id subject relation object state why author places) #:transparent)
(struct change (id field before after) #:transparent)
(struct step (id copy number seen label author time changes role undoes group) #:transparent)

(define id/c (and/c string? (lambda (s) (< 0 (string-length s) 200))))
(define (plain/c v) (or (string? v) (boolean? v) (exact-integer? v) (and (flonum? v) (< -inf.0 v +inf.0)) (and (list? v) (andmap plain/c v))))
(define object/c (or/c ref? plain/c))
(define reserved '(kind subject relation object state why author places removed))
(define fields/c (hash/c (and/c symbol? (lambda (k) (not (memq k reserved)))) plain/c #:immutable #t))
(define state/c (or/c 'proposed 'confirmed 'refused))
;; What a field of an entry can hold in a step: 'absent where there was none, and a name such as a thing's kind is a symbol
(define value/c (or/c symbol? object/c (listof passage?)))

;; entries: id -> hash of a field's name to its value. A thing has a kind, a fact a subject. order: id -> when it first came.
;; next: the number of the next step or thing that is made in this copy. seen: copy -> the number of its last step in here.
(struct store (entries order steps copy next seen) #:transparent)
(define (new-copy-name) (bytes->hex-string (crypto-random-bytes 5)))
(define (empty-store) (store (hash) (hash) '() (new-copy-name) 1 (hash)))
(define (store-fork s) (struct-copy store s [copy (new-copy-name)] [next 1]))
(define current-clock (make-parameter current-seconds))
;; Whether the same steps led to both.
(define (store-same? a b) (or (eq? (store-steps a) (store-steps b)) (equal? (map plain-step (store-steps a)) (map plain-step (store-steps b)))))
(define (plain-step x) (struct-copy step x [group #f]))

(define (store-from-steps steps)
  (for/fold ([s (empty-store)]) ([x (in-list steps)])
    (define after (for/fold ([s s]) ([c (in-list (step-changes x))]) (put s (change-id c) (change-field c) (change-after c))))
    (struct-copy store after [steps (cons x (store-steps after))]
                 [seen (hash-update (store-seen after) (step-copy x) (lambda (n) (max n (step-number x))) 0)])))

;; ---- asking -----------------------------------------------------------------------------------------

(define (store-value s id field) (hash-ref (hash-ref (store-entries s) id (hasheq)) field 'absent))
(define (entry s id) (define e (hash-ref (store-entries s) id #f)) (and e (not (eq? #t (hash-ref e 'removed #f))) e))
(define (entry->thing id e)
  (thing id (hash-ref e 'kind) (for/hasheq ([(k v) (in-hash e)] #:unless (memq k '(kind removed))) (values k v))))
(define (entry->fact id e)
  (define (get k) (hash-ref e k))
  (fact id (get 'subject) (get 'relation) (get 'object) (get 'state) (get 'why) (get 'author) (get 'places)))
(define (store-thing s id) (define e (entry s id)) (and e (hash-has-key? e 'kind) (entry->thing id e)))
(define (store-fact s id) (define e (entry s id)) (and e (hash-has-key? e 'subject) (entry->fact id e)))
(define (in-order s entries id-of) (sort entries < #:key (lambda (e) (hash-ref (store-order s) (id-of e))) #:cache-keys? #t))
(define (living s) (for/list ([(id e) (in-hash (store-entries s))] #:unless (eq? #t (hash-ref e 'removed #f))) (cons id e)))
(define (store-things s [kind #f])
  (define (wanted? k) (cond [(not kind) #t] [(symbol? kind) (eq? kind k)] [else (memq k kind)]))
  (in-order s (for/list ([p (in-list (living s))] #:when (and (hash-has-key? (cdr p) 'kind) (wanted? (hash-ref (cdr p) 'kind)))) (entry->thing (car p) (cdr p))) thing-id))
(define (thing-field t name [default ""]) (hash-ref (thing-fields t) name default))

;; from: a thing's id. to: a thing's id, for the other end of a link. A refused fact shows only when it is asked for.
(define (store-facts s #:from [from #f] #:to [to #f] #:relation [relation #f] #:states [states '(confirmed proposed)])
  (define object (and to (ref to)))
  (in-order s
    (for/list ([p (in-list (living s))]
               #:do [(define e (cdr p))]
               #:when (hash-has-key? e 'subject)
               #:when (or (not from) (equal? from (hash-ref e 'subject)))
               #:when (or (not to) (equal? object (hash-ref e 'object)))
               #:when (or (not relation) (eq? relation (hash-ref e 'relation)))
               #:when (memq (hash-ref e 'state) states))
      (entry->fact (car p) e))
    fact-id))
(define (fact-target s f) (and (ref? (fact-object f)) (store-thing s (ref-id (fact-object f)))))
;; The same fact stated twice, also in two copies, is one.
(define (fact-id-of subject relation object)
  (define said (list subject (symbol->string relation) (if (ref? object) (list 'thing (ref-id object)) object)))
  (string-append "f-" (substring (sha1 (open-input-string (format "~s" said))) 0 20)))

;; What rules may use: what a thing is, its fields, and the facts that are confirmed. What is only proposed never gets here.
(define (store-triples s)
  (append
   (for*/list ([t (in-list (store-things s))] [p (in-list (cons (cons 'kind (symbol->string (thing-kind t))) (sort (hash->list (thing-fields t)) symbol<? #:key car)))])
     (list (thing-id t) (car p) (cdr p)))
   (for/list ([f (in-list (store-facts s #:states '(confirmed)))])
     (list (fact-subject f) (fact-relation f) (if (ref? (fact-object f)) (ref-id (fact-object f)) (fact-object f))))))

;; ---- changing ---------------------------------------------------------------------------------------

(define (put s id field value)
  (define entries (store-entries s))
  (define old (hash-ref entries id (hasheq)))
  (define new (if (eq? value 'absent) (hash-remove old field) (hash-set old field value)))
  (struct-copy store s [entries (if (hash-empty? new) (hash-remove entries id) (hash-set entries id new))]
               [order (if (hash-has-key? (store-order s) id) (store-order s) (hash-set (store-order s) id (hash-count (store-order s))))]))
(define (put-all s id fields) (for/fold ([s s]) ([(k v) (in-hash fields)]) (put s id k v)))
(define (check-there who s id) (unless (store-thing s id) (raise-arguments-error who "there is no such thing" "id" id)))

(define (add-thing s kind fields)
  (define id (format "~a-~a" (store-copy s) (store-next s)))
  (values (put-all (struct-copy store s [next (add1 (store-next s))]) id (hash-set fields 'kind kind)) id))
(define (set-field s id name value)
  (check-there 'set-field s id)
  (define before (store-value s id name))
  (define changed (put s id name value))
  (if (and (string? before) (string? value)) (move-passages changed id name before value '()) changed))
;; One that is there already, or was refused or removed, is stated anew.
(define (add-fact s subject relation object #:state [state 'confirmed] #:why [why ""] #:author [author "you"] #:places [places '()])
  (check-there 'add-fact s subject)
  (when (ref? object) (check-there 'add-fact s (ref-id object)))
  (define id (fact-id-of subject relation object))
  (values (put-all (put s id 'removed 'absent) id
                   (hasheq 'subject subject 'relation relation 'object object 'state state 'why why 'author author 'places places))
          id))
(define (set-fact-state s id state)
  (unless (store-fact s id) (raise-arguments-error 'set-fact-state "there is no such fact" "id" id))
  (put s id 'state state))
;; A thing goes with every fact that it is an end of. Nothing of them is lost: they are only marked.
(define (remove-entry s id)
  (define facts (for/list ([p (in-list (living s))] #:when (or (equal? id (hash-ref (cdr p) 'subject #f)) (equal? (ref id) (hash-ref (cdr p) 'object #f)))) (car p)))
  (for/fold ([s s]) ([id (in-list (if (entry s id) (cons id facts) '()))]) (put s id 'removed #t)))

;; The texts are the same up to one place and from another on: a passage before it stays, one after it moves, and one that was
;; written into goes. A fact that has lost its last passage goes too.
(define (move-passages s id field before after except)
  (define shorter (min (string-length before) (string-length after)))
  (define head (or (for/first ([i (in-range shorter)] #:unless (char=? (string-ref before i) (string-ref after i))) i) shorter))
  (define tail
    (or (for/first ([i (in-range (- shorter head))]
                    #:unless (char=? (string-ref before (- (string-length before) i 1)) (string-ref after (- (string-length after) i 1)))) i)
        (- shorter head)))
  (define old-end (- (string-length before) tail))
  (define shift (- (string-length after) (string-length before)))
  (define (moved p)
    (match-define (passage in start end words) p)
    (cond [(or (not (eq? in field)) (<= end head)) p]
          [(>= start old-end) (passage in (+ start shift) (+ end shift) words)]
          [else #f]))
  (for/fold ([s s]) ([f (in-list (store-facts s #:from id #:states '(confirmed proposed refused)))]
                     #:unless (or (null? (fact-places f)) (member (fact-id f) except)))
    (define places (filter-map moved (fact-places f)))
    (cond [(null? places) (put s (fact-id f) 'removed #t)]
          [else (put s (fact-id f) 'places places)])))

(define (differences before after)
  (define a (store-entries before))
  (define b (store-entries after))
  (define order (store-order after))
  (define ids (for/list ([id (in-list (remove-duplicates (append (hash-keys a) (hash-keys b))))] #:unless (eq? (hash-ref a id #f) (hash-ref b id #f))) id))
  (for*/list ([id (in-list (sort ids < #:key (lambda (id) (hash-ref order id))))]
              [old (in-value (hash-ref a id (hasheq)))]
              [new (in-value (hash-ref b id (hasheq)))]
              [k (in-list (sort (remove-duplicates (append (hash-keys old) (hash-keys new))) symbol<?))]
              #:unless (equal? (hash-ref old k 'absent) (hash-ref new k 'absent)))
    (change id k (hash-ref old k 'absent) (hash-ref new k 'absent))))

(define (add-step s label author changes role undoes group)
  (define n (store-next s))
  (define copy (store-copy s))
  (define x (step (format "~a-~a" copy n) copy n (store-seen s) label author ((current-clock)) changes role undoes group))
  (struct-copy store s [next (add1 n)] [seen (hash-set (store-seen s) copy n)] [steps (cons x (store-steps s))]))

;; proc takes the store to the changed one. Changes in a row with one group and one author are one step, as typing in a field is.
(define (store-change s label proc #:author [author "you"] #:group [group #f])
  (define after (proc s))
  (define changes (differences s after))
  (define last (and group (pair? (store-steps s)) (car (store-steps s))))
  (cond
    [(null? changes) s]
    [(and last (eq? 'change (step-role last)) (equal? group (step-group last)) (equal? author (step-author last)) (equal? (store-copy s) (step-copy last)))
     (struct-copy store after [steps (cons (struct-copy step last [changes (joined (step-changes last) changes)]) (cdr (store-steps s)))])]
    [else (add-step after label author changes 'change #f group)]))
;; States a field anew, also with the value that it has: a step that chooses between what two copies made of it (merge.rkt)
(define (store-settle s label id field value #:author [author "you"])
  (add-step (put s id field value) label author (list (change id field (store-value s id field) value)) 'change #f #f))
(define (joined first then)
  (define (key c) (cons (change-id c) (change-field c)))
  (define later (for/hash ([c (in-list then)]) (values (key c) c)))
  (define both
    (append (for/list ([c (in-list first)]) (define b (hash-ref later (key c) #f)) (if b (struct-copy change c [after (change-after b)]) c))
            (let ([earlier (for/hash ([c (in-list first)]) (values (key c) #t))]) (filter (lambda (c) (not (hash-ref earlier (key c) #f))) then))))
  (filter (lambda (c) (not (equal? (change-before c) (change-after c)))) both))

;; ---- going back -------------------------------------------------------------------------------------

;; Undo and Redo are steps as well, so the list of steps tells all that happened. A step stands until one that stands takes it back.
(define (standing s)
  (for/fold ([gone (hash)] #:result (lambda (x) (not (hash-ref gone (step-id x) #f)))) ([x (in-list (store-steps s))])
    (if (and (step-undoes x) (not (hash-ref gone (step-id x) #f))) (hash-set gone (step-undoes x) #t) gone)))
(define (step-standing? s x) ((standing s) x))
(define (store-next-undo s)
  (define stands? (standing s))
  (for/first ([x (in-list (store-steps s))] #:when (and (eq? 'change (step-role x)) (stands? x))) x))
(define (store-next-redo s)
  (define stands? (standing s))
  (for/first ([x (in-list (takef (store-steps s) (lambda (x) (not (eq? 'change (step-role x))))))]
              #:when (and (eq? 'undo (step-role x)) (stands? x)))
    x))
(define (store-undo s #:author [author "you"]) (go s (store-next-undo s) author))
(define (store-redo s #:author [author "you"]) (go s (store-next-redo s) author))
(define (go s x author)
  (define r (if x (store-take-back s (step-id x) #:author author) s))
  (if (string? r) s r))

;; Takes back one step, wherever it is in the list, or says why that can't be done: something later was built on it.
(define (store-take-back s id #:author [author "you"])
  (define x (findf (lambda (x) (equal? id (step-id x))) (store-steps s)))
  (cond
    [(not x) "There is no such step."]
    [(not (step-standing? s x)) "It is taken back already."]
    [else
     (define changes (step-changes x))
     (define (now c) (store-value s (change-id c) (change-field c)))
     ;; where a link stands follows from the text, so a text that was edited since doesn't hold the link's step in place
     (define (free? c) (eq? 'places (change-field c)))
     (define in-the-way (findf (lambda (c) (not (or (free? c) (equal? (now c) (change-after c))))) changes))
     (define back
       (for/fold ([s s]) ([c (in-list changes)] #:unless (and (free? c) (not (eq? 'absent (change-before c))) (not (equal? (now c) (change-after c)))))
         (put s (change-id c) (change-field c) (change-before c))))
     (define own (map change-id changes))
     (define after
       (for/fold ([s back]) ([c (in-list changes)] #:when (and (not (memq (change-field c) reserved)) (string? (change-before c)) (string? (change-after c))))
         (move-passages s (change-id c) (change-field c) (change-after c) (change-before c) own)))
     (define loose
       (for/first ([p (in-list (living after))] #:unless (whole? after (cdr p))) (car p)))
     (cond
       [(or in-the-way loose)
        (define later (takef (store-steps s) (lambda (y) (not (eq? x y)))))
        (define (touches? y)
          (for/or ([c (in-list (step-changes y))])
            (if in-the-way (and (equal? (change-id c) (change-id in-the-way)) (eq? (change-field c) (change-field in-the-way))) (equal? (change-id c) loose))))
        (define y (findf touches? later))
        (if y (format "A later step was built on it: ~a, by ~a." (step-label y) (step-author y)) "Something later was built on it.")]
       [else
        (define role (if (eq? 'undo (step-role x)) 'redo 'undo))
        (add-step after (format "~a: ~a" (if (eq? role 'undo) "Undo" "Redo") (string-trim (step-label x) #px"(Undo|Redo): " #:right? #f #:repeat? #t))
                  author (differences s after) role id #f)])]))
;; A thing has a kind. A fact has all its parts, and both its ends are there.
(define (whole? s e)
  (cond [(hash-has-key? e 'subject)
         (define o (hash-ref e 'object 'absent))
         (and (store-thing s (hash-ref e 'subject)) (not (eq? o 'absent)) (or (not (ref? o)) (store-thing s (ref-id o))) #t)]
        [else (hash-has-key? e 'kind)]))
