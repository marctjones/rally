#lang racket/base
;; Work (layer 1): what a program is about, as one immutable value, with the steps that led to it. Undo, a list of what was done and by
;; whom, and taking back any one step follow from it, for data as they do for a text. It knows no window and no file.
;;
;;   (define state (signal (work (hash 'title "Lease" 'open? #t))))
;;   (signal-update! state (lambda (w) (work-change w "Close" (lambda (v) (hash-set v 'open? #f)))))
;;   (work-value (signal-peek state))   (work-undo-action state)   (work-steps (signal-peek state))
;;
;; A change is a function from the old value to the new one, so a program can also call it to see what would come of it. What was
;; changed is found by comparing the two: in hashes key by key, also in hashes within them, in a list by position, and in anything else
;; as a whole. So two steps that changed different keys can be taken back in any order, and two that changed one struct only in turn.
;;
;; Who made a step is (current-author) unless the program says otherwise. #:undo-wants says whose steps Undo takes back, for each author
;; #t or #f; every step is kept and listed either way.
;;
;; The steps are not in the program's file unless it puts them there: whoever gets the file could read what was deleted, and by whom.
;; (work->steps-data w) is what it would put there, plain data for `write` or for JSON, and (work-restart w v #:steps data) begins with them.
;; Each step also knows the runs of commands that made it (command-run.rkt), so that a script can be made of steps afterwards. A step that no
;; command made, or that something else changed too, has none.
;; They are written as what each did to the value after it, so the value itself is not in them, and steps that don't lead to v are left out.
(require "../base/contract.rkt" racket/list racket/match "../base/text-lib.rkt" "../base/words.rkt" "action.rkt" "request.rkt" "command-run.rkt" "signal.rkt")
(define off/c (flat-named-contract 'off-because? (lambda (v) (off-because? v))))
(provide
 (contract-out
  [work (->* (any/c) (#:undo-wants (-> any/c any/c) #:check (or/c #f (-> any/c (or/c #f string?))) #:limit (or/c exact-positive-integer? #f)) work?)]
  [work? (-> any/c boolean?)]
  [work-value (-> work? any/c)]
  [work-history (-> work? history?)]
  [work-restart (->* (work? any/c) (#:steps any/c #:data->value (or/c #f (-> any/c any/c))) work?)]
  [work->steps-data (->* (work?) (#:value->data (or/c #f (-> any/c any/c))) list?)]
  [work-forget-steps (-> work? work?)]
  [work-change (->* (work? string? (-> any/c any/c)) (#:author any/c #:group any/c) work?)]
  [work-pause (-> work? work?)]
  [work-undo (-> work? work?)]
  [work-redo (-> work? work?)]
  [work-take-back (->* (work? exact-nonnegative-integer?) (#:dependents (or/c 'refuse 'with)) work?)]
  [work-undo-off (-> work? (or/c #f off/c))]
  [work-redo-off (-> work? (or/c #f off/c))]
  [work-take-back-off (->* (work? exact-nonnegative-integer?) (#:dependents (or/c 'refuse 'with)) (or/c #f off/c))]
  [work-steps (-> work? (listof work-step?))]
  [struct work-step ([id exact-nonnegative-integer?] [label string?] [author any/c] [time real?] [number exact-nonnegative-integer?] [runs (listof done?)])]
  [work-runs-ever (-> work? (listof done?))]
  [work-differences (-> any/c any/c (listof (cons/c (or/c 'add 'remove 'change) list?)))]
  [work-undo-action (->* (signal?) (#:move (-> (-> work? work?) any)) action?)]
  [work-redo-action (->* (signal?) (#:move (-> (-> work? work?) any)) action?)]))

;; group: for a next change of the same thing to join the last one: (list what mark before), before the work without that step; or #f
;; made: a step's id -> (cons number runs), what command-run.rkt has of it
(struct work* (value history group queue check limit made)
  #:property prop:custom-write (lambda (w out _mode) (let ([n (length (history-steps (work*-history w)))]) (fprintf out "#<work: ~a step~a>" n (if (= n 1) "" "s")))))
(struct work-step (id label author time number runs) #:transparent)
(define (work? v) (work*? v))
(define (work-value w) (work*-value w))
(define (work-history w) (work*-history w))

;; The queue that keeps what Undo passes over: without it such a step would be background, and in no list.
(define everyone (undo-queue 'everyone (lambda (_) #t)))
(define (new-history queue limit) (make-history #:queues (list queue everyone) #:limit limit))
(define (work v #:undo-wants [wants? (lambda (_) #t)] #:check [check #f] #:limit [limit 10000])
  (define queue (undo-queue 'undo wants?))
  (work* v (new-history queue limit) #f queue check limit (hasheqv)))
;; Another value altogether, as when a file was opened: nothing of the old one can be undone.
(define (work-restart w v #:steps [data #f] #:data->value [data->value #f])
  (define fresh (struct-copy work* w [value v] [history (new-history (work*-queue w) (work*-limit w))] [group #f] [made (hasheqv)]))
  (if data (with-steps fresh data data->value) fresh))
(define (work-forget-steps w) (work-restart w (work*-value w)))

;; ---- changing ---------------------------------------------------------------------------------------

;; Changes in a row with one group and one author are one step, as typing in a field is, until something else happens or work-pause.
(define (work-change w label f #:author [author (current-author)] #:group [group #f])
  (define old (work*-value w))
  (define new (f old))
  (define c (difference old new))
  (cond
    [(change-empty? c) w]
    [else
     (define of (and group (cons author group)))
     (define last (let ([g (work*-group w)]) (and of g (equal? of (car g)) g)))
     (define mark (cond [last (cadr last)] [of (gensym)] [else #f]))
     (define before (if last (caddr last) w))
     (define g (and of (list of mark before)))
     (cond
       ;; back where the step began, as when a field undid its own typing: then it is no step
       [(and last (change-empty? (difference (work*-value before) new))) (struct-copy work* before [group g])]
       [else
        (define h (history-record (work*-history w) c old #:source author #:author author #:label label #:group mark #:time (current-seconds)))
        (struct-copy work* w [value new] [group g] [history h] [made (made-by (work*-made w) h (or (current-runs) '()))])])]))
;; made, with who made the last step of h. A step that goes on, as typing does, has what made the parts of it, and nothing when one of them was no command
(define (made-by made h runs)
  (define id (history-current h))
  (define known (hash-ref made id #f))
  (define now
    (cond [(not known) (cons (if (pair? runs) (done-number (first runs)) (next-number)) runs)]
          [(or (null? runs) (null? (cdr known))) (cons (car known) '())]
          [else (cons (car known) (for/fold ([all (cdr known)]) ([r (in-list runs)]) (one-more all r)))]))
  (define kept (if (and (history-limit h) (> (hash-count made) (* 2 (history-limit h)))) (without-old made h) made))
  (hash-set kept id now))
;; The history lets go of its oldest steps, whose numbers are the lowest
(define (without-old made h)
  (define first-kept (apply min (history-steps h)))
  (for/hasheqv ([(id m) (in-hash made)] #:when (>= id first-kept)) (values id m)))
;; Setting one field of one thing again and again, as letters are typed, comes to the last time
(define (one-more all r)
  (define before (last all))
  (define (things d) (for/list ([u (in-list (done-uses d))] #:when (use-kind u)) (cons (use-name u) (use-value u))))
  (cond [(memq r all) all]
        [(and (done-typed? r) (done-typed? before) (eq? (done-command before) (done-command r)) (equal? (things before) (things r))) (append (drop-right all 1) (list r))]
        [else (append all (list r))]))
;; Every run that made a step of w, also of one that was taken back
(define (work-runs-ever w) (append-map cdr (hash-values (work*-made w))))
(define (work-pause w) (if (work*-group w) (struct-copy work* w [group #f]) w))

;; What was changed, as a kind of change that can say of two whether they have to do with one another.
(define (difference old new) (change-of (compared old new) old))
;; As data: (list 'keys (list path old new) ...), (list 'items from olds news) or (list 'whole old new)
(define (compared old new)
  (cond [(and (table? old) (table? new)) (cons 'keys (table-differences old new))]
        [(and (list? old) (list? new)) (spliced old new)]
        [else (list 'whole old new)]))
(define (change-of d v)
  (match d
    [(cons 'keys ds) (let-values ([(gone set) (partition (lambda (d) (eq? none (third d))) ds)])
                         (keyed-change-of-many (for/list ([d (in-list set)]) (cons (first d) (third d))) (map first gone)))]
    [(list 'items from olds news) (list-splice v from (+ from (length olds)) news)]
    [(list 'whole old new) (value-change old new)]))
(define (spliced old new)
  (define (shared a b) (let loop ([a a] [b b] [n 0]) (if (and (pair? a) (pair? b) (equal? (car a) (car b))) (loop (cdr a) (cdr b) (add1 n)) n)))
  (define from (shared old new))
  (define-values (a b) (values (list-tail old from) (list-tail new from)))
  (define end (shared (reverse a) (reverse b)))
  (list 'items from (drop-right a end) (drop-right b end)))
(define none (string->uninterned-symbol "none"))
(define (table? v) (and (hash? v) (immutable? v)))
;; -> a list of (list path old new), `none` for what is not there
(define (table-differences a b)
  (define gone (for/list ([(k v) (in-hash a)] #:unless (hash-has-key? b k)) (list (list k) v none)))
  (for/fold ([found gone]) ([(k new) (in-hash b)])
    (define old (hash-ref a k none))
    (cond [(eq? old new) found]
          [(and (table? old) (table? new)) (for/fold ([found found]) ([d (in-list (table-differences old new))]) (cons (cons (cons k (car d)) (cdr d)) found))]
          [(equal? old new) found]
          [else (cons (list (list k) old new) found)])))
;; For a program that writes only what changed to a store of its own; also after an Undo, since only the two values count.
;; Each is (list 'add path new), (list 'remove path old) or (list 'change path old new), and a path is a list of keys.
(define (work-differences old new)
  (define (said d)
    (define-values (path a b) (apply values d))
    (cond [(eq? a none) (list 'add path b)] [(eq? b none) (list 'remove path a)] [else (list 'change path a b)]))
  (cond [(and (table? old) (table? new)) (map said (table-differences old new))]
        [(equal? old new) '()]
        [else (list (list 'change '() old new))]))

;; ---- going back -------------------------------------------------------------------------------------

;; Each step back gives a work whatever happens: the same one (eq?) where the step can't be made, so that `(signal-update! state work-undo)`
;; never loses it. Why it can't be made is asked apart, by the same name with -off.
(define (work-undo w) (or-same (undone w) w))
(define (work-redo w) (or-same (redone w) w))
(define (work-take-back w id #:dependents [dependents 'refuse]) (or-same (taken-back w id dependents) w))
(define (work-undo-off w) (why-not (undone w)))
(define (work-redo-off w) (why-not (redone w)))
(define (work-take-back-off w id #:dependents [dependents 'refuse]) (why-not (taken-back w id dependents)))
(define (or-same got w) (if (work? got) got w))
(define (why-not got) (and (not (work? got)) got))

;; What a history's move gives, put in place; or why it can't be done
(define (moved w history change otherwise)
  (cond
    [(not change) (otherwise)]
    [else
     (define-values (v _back) (change-apply change (work*-value w)))
     (define wrong (and (work*-check w) ((work*-check w) v)))
     (if wrong (off-because wrong) (struct-copy work* w [value v] [history history] [group #f]))]))
(define (undone w)
  (define h (work*-history w))
  (define-values (after change _) (history-undo h (work*-value w)))
  (moved w after change
         (lambda ()
           ;; a step that Undo wants may have nothing left to take back, since another's step stands in its place: that one is named
           (define mine (history-steps h #:queue (work*-queue w)))
           (define later (if (pair? mine) (undo-plan-dependents (history-undo-plan h (work*-value w) (car mine))) '()))
           (define id (or (history-obstacle h) (and (pair? later) (car later))))
           (off-because (if id (built-on h id) (word 'nothing-to-undo))))))
(define (redone w)
  (define-values (after change _) (history-redo (work*-history w) (work*-value w)))
  (moved w after change (lambda () (off-because (word 'nothing-to-redo)))))

;; Any step, whoever made it and whatever came after. 'with: what was built on it goes too.
(define (taken-back w id dependents)
  (define h (work*-history w))
  (cond
    [(not (memv id (history-steps h))) (off-because (word 'step-gone))]
    [else
     (define-values (after change _) (history-undo-at h (work*-value w) id #:dependents dependents))
     (moved w after change
            (lambda ()
              (define plan (history-undo-plan h (work*-value w) id #:dependents dependents))
              (define later (undo-plan-dependents plan))
              (off-because (built-on h (if (pair? later) (car later) (undo-plan-obstacle plan))))))]))
(define (built-on h id)
  (cond
    [(not (exact-integer? id)) (word 'cannot-tell-apart)]
    [else
     (define a (history-node-author h id))
     (define label (history-node-label h id))
     (define who (cond [(author? a) (author-name a)] [(string? a) a] [else ""]))
     (cond [(string=? who "") (word 'built-on label)] [else (word 'built-on-by label who)])]))

;; The steps that led to the value, the newest first. One that was taken back is not among them.
(define (work-steps w)
  (define h (work*-history w))
  (for/list ([id (in-list (history-steps h))])
    (define m (hash-ref (work*-made w) id '(0)))
    (work-step id (history-node-label h id) (history-node-author h id) (history-node-time h id) (car m) (cdr m))))

;; ---- the steps as data --------------------------------------------------------------------------------

;; The newest first, each as (list label author time what-changed), and then, where commands made it, what they were. They are the steps that stand, each as it would be had those that were
;; taken back never been: nothing of these is left in them. They end early at one that can't be told from what came later.
(define (work->steps-data w #:value->data [value->data #f])
  (define h (work*-history w))
  (define standing (for/hasheqv ([id (in-list (history-steps h))]) (values id #t)))
  (define (stands? m) (hash-has-key? standing (history-moment-step m)))
  (define (data m before v d)
    (define id (history-moment-step m))
    (define runs (cdr (hash-ref (work*-made w) id '(0))))
    (list* (history-node-label h id) (author->data (history-node-author h id)) (history-node-time h id)
          (map-parts (or d (compared before v)) (lambda (x) (value->plain x value->data)))
          (if (null? runs) '() (list (value->plain (map done->data runs) #f)))))
  ;; from the oldest on. without: what leaves out, of the value the history had there, all that was taken back in the end, or #f for nothing.
  ;; before: the value so left. Where that can't be worked out, only the steps after the last one that was taken back count.
  (let loop ([ms (reverse (for/list ([m (history-past h (work*-value w))]) m))] [without #f] [before #f] [found '()])
    (match ms
      ['() found]
      [(cons m later)
       (define-values (v back) (values (history-moment-value m) (history-moment-back m)))
       (cond
         [(not back) (loop later #f v '())]
         [else
          (define-values (was forth) (change-apply back v))
          (define next
            (cond [(not (stands? m)) (if without (change-compose back without forth) back)]
                  [without (let-values ([(c _) (change-rebase without forth back)]) c)]
                  [else 'none]))
          (cond
            [(not next)
             (define after (or (for/last ([l (in-list (list-tails ms))] #:unless (stands? (car l))) l) ms))
             (loop (cdr after) #f (history-moment-value (car after)) '())]
            [else
             (define y (and (not (eq? next 'none)) (not (change-empty? next)) next))
             (define now (if y (let-values ([(v* _) (change-apply y v)]) v*) v))
             (define d (and (stands? m) (not without) (not y) (keyed-change? back) (table? v)
                            (cons 'keys (for/list ([p (in-list (keyed-change-paths back))]) (list p (at-path was p) (at-path v p))))))
             (loop later y now (if (and (stands? m) (not (equal? before now))) (cons (data m before now d) found) found))])])])))
(define (list-tails l) (if (null? l) '() (cons l (list-tails (cdr l)))))
(define (at-path v path)
  (cond [(null? path) v] [(hash? v) (at-path (hash-ref v (car path) none) (cdr path))] [else none]))
;; f on every value and key in what `compared` gives, and names as strings
(define (map-parts d f)
  (match d
    [(cons 'keys ds) (cons "keys" (for/list ([d (in-list ds)]) (list (map f (first d)) (f (second d)) (f (third d)))))]
    [(list 'items from olds news) (list "items" from (map f olds) (map f news))]
    [(list 'whole old new) (list "whole" (f old) (f new))]))

(define-logger rally-work)
;; w, which has no steps yet, with those in the data. What is read can come from anywhere, so each step has to fit the value after it.
(define (with-steps w data data->value)
  (define v (work*-value w))
  (define read (lambda (x) (plain->value x data->value)))
  (with-handlers ([exn:fail? (lambda (e) (log-rally-work-warning "the steps are left out: ~a" (exn-message e)) w)])
    (define-values (start steps)           ; the steps oldest first, with what changed
      (for/fold ([v v] [steps '()]) ([x (in-list data)])
        (match-define (list* (? string? label) author (? exact-nonnegative-integer? time) what (and more (or '() (list _)))) x)
        (define d (parts->compared what read))
        (define before (went-back d v))
        (values before (cons (list label (data->author author) time d (if (null? more) '() (plain->value (car more) #f))) steps))))
    (define-values (h end made)
      (for/fold ([h (work*-history w)] [v start] [made (hasheqv)]) ([x (in-list steps)])
        (match-define (list label author time d runs) x)
        (define c (change-of d v))
        (define-values (after _) (change-apply c v))
        (define next (history-record h c v #:source author #:author author #:label label #:time time))
        (define by (map (lambda (d) (data->done d author time)) runs))
        (values next after (hash-set made (history-current next) (cons (if (pair? by) (done-number (first by)) (next-number)) by)))))
    (unless (equal? end v) (error "they lead to another value"))
    (struct-copy work* w [history h] [made made])))
(define (parts->compared what read)
  (define (or-none x) (if (equal? x '("none")) none (read x)))
  (match what
    [(list "keys" (list (? pair? paths) olds news) ...) (cons 'keys (for/list ([p (in-list paths)] [o (in-list olds)] [n (in-list news)]) (list (map read p) (or-none o) (or-none n))))]
    [(list "items" (? exact-nonnegative-integer? from) (? list? olds) (? list? news)) (list 'items from (map read olds) (map read news))]
    [(list "whole" old new) (list 'whole (read old) (read new))]))
;; The value before a step, from the one after it, which must be as the step left it
(define (went-back d v)
  (define (fits! a b) (unless (equal? a b) (error "a step does not fit the value")))
  (match d
    [(cons 'keys ds)
     (for/fold ([v v]) ([d (in-list ds)])
       (match-define (list path old new) d)
       (let at ([v v] [path path])
         (define k (first path))
         (fits! #t (table? v))
         (cond [(pair? (rest path)) (hash-set v k (at (hash-ref v k none) (rest path)))]
               [else (fits! (hash-ref v k none) new) (if (eq? old none) (hash-remove v k) (hash-set v k old))])))]
    [(list 'items from olds news)
     (fits! #t (and (list? v) (<= (+ from (length news)) (length v))))
     (define-values (head tail) (split-at v from))
     (fits! (take tail (length news)) news)
     (append head olds (drop tail (length news)))]
    [(list 'whole old new) (fits! v new) old]))

(define (author->data a)
  (cond [(author? a) (list "author" (symbol->string (author-kind a)) (author-name a))] [else (value->plain a #f)]))
(define (data->author d)
  (match d
    [(list "author" (and kind (or "script" "client" "extension")) (? string? name)) (author (string->symbol kind) name)]
    [_ (plain->value d #f)]))

;; A value as strings, numbers, booleans and lists alone. A list says what it stands for by its first item. own: the program's, for what has no
;; form here, such as a struct; it gives something that has one.
(define (value->plain v own)
  (define (more x) (value->plain x own))
  (cond
    [(eq? v none) '("none")]
    [(or (string? v) (boolean? v) (exact-integer? v)) (if (string? v) (string->immutable-string v) v)]
    [(and (flonum? v) (< -inf.0 v +inf.0)) v]
    [(number? v) (list "number" (number->string v))]
    [(and (symbol? v) (symbol-interned? v)) (list "symbol" (symbol->string v))]
    [(list? v) (cons "list" (map more v))]
    [(table? v) (cons (cond [(hash-equal? v) "hash"] [(hash-eqv? v) "hasheqv"] [(hash-eq? v) "hasheq"] [else (raise-arguments-error 'work->steps-data "a hash of this kind has no form as data" "hash" v)])
                      (for/list ([(k x) (in-hash v)]) (list (more k) (more x))))]
    [own (list "own" (value->plain (own v) #f))]
    [else (raise-arguments-error 'work->steps-data "this has no form as data: give a #:value->data that has one for it" "value" v)]))
(define (plain->value d own)
  (define (more x) (plain->value x own))
  (define (pairs l) (for/list ([p (in-list l)]) (match p [(list k x) (cons (more k) (more x))])))
  (match d
    [(or (? string?) (? boolean?) (? exact-integer?) (? flonum?)) d]
    [(list "number" (? string? s))       ; without #, for #e can ask for a number of any size
     (let ([n (and (not (regexp-match? #rx"#" s)) (string->number s 10))]) (if (number? n) n (error "it is no number")))]
    [(list "symbol" (? string? s)) (string->symbol s)]
    [(cons "list" l) (map more l)]
    [(cons "hash" l) (make-immutable-hash (pairs l))]
    [(cons "hasheqv" l) (make-immutable-hasheqv (pairs l))]
    [(cons "hasheq" l) (make-immutable-hasheq (pairs l))]
    [(list "own" x) (if own (own (plain->value x #f)) (error "a value of the program's own, and no #:data->value"))]
    [_ (error "it is not what work->steps-data gives")]))

;; ---- actions ----------------------------------------------------------------------------------------

;; state: a signal of the work. move: puts another in its place, by a function from the old one; for a program that does more then
(define ((going id name keys go off) state #:move [move (lambda (f) (signal-update! state f))])
  (action id (string-append "&" (word name)) #:keys keys
          #:enabled? (signal-map (lambda (w) (or (off w) #t)) state)
          #:run (lambda () (move go))))
(define work-undo-action (going 'undo 'undo '((meta #\z)) work-undo work-undo-off))
(define work-redo-action (going 'redo 'redo '((meta shift #\z)) work-redo work-redo-off))
