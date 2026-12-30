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
(require "../base/contract.rkt" "../base/text-lib.rkt" "../base/words.rkt" "action.rkt" "request.rkt" "signal.rkt")
(define off/c (flat-named-contract 'off-because? (lambda (v) (off-because? v))))
(provide
 (contract-out
  [work (->* (any/c) (#:undo-wants (-> any/c any/c) #:check (or/c #f (-> any/c (or/c #f string?))) #:limit (or/c exact-positive-integer? #f)) work?)]
  [work? (-> any/c boolean?)]
  [work-value (-> work? any/c)]
  [work-history (-> work? history?)]
  [work-restart (-> work? any/c work?)]
  [work-change (->* (work? string? (-> any/c any/c)) (#:author any/c #:group any/c) work?)]
  [work-pause (-> work? work?)]
  [work-undo (-> work? (or/c work? off/c))]
  [work-redo (-> work? (or/c work? off/c))]
  [work-take-back (->* (work? exact-nonnegative-integer?) (#:dependents (or/c 'refuse 'with)) (or/c work? off/c))]
  [work-steps (-> work? (listof work-step?))]
  [struct work-step ([id exact-nonnegative-integer?] [label string?] [author any/c] [time real?])]
  [work-differences (-> any/c any/c (listof (cons/c (or/c 'add 'remove 'change) list?)))]
  [work-undo-action (->* (signal?) (#:move (-> (-> work? work?) any)) action?)]
  [work-redo-action (->* (signal?) (#:move (-> (-> work? work?) any)) action?)]))

;; group: for a next change of the same thing to join the last one: (list what mark before), before the work without that step; or #f
(struct work* (value history group queue check limit)
  #:property prop:custom-write (lambda (w out _mode) (fprintf out "#<work: ~a steps>" (length (history-steps (work*-history w))))))
(struct work-step (id label author time) #:transparent)
(define (work? v) (work*? v))
(define (work-value w) (work*-value w))
(define (work-history w) (work*-history w))

;; The queue that keeps what Undo passes over: without it such a step would be background, and in no list.
(define everyone (undo-queue 'everyone (lambda (_) #t)))
(define (new-history queue limit) (make-history #:queues (list queue everyone) #:limit limit))
(define (work v #:undo-wants [wants? (lambda (_) #t)] #:check [check #f] #:limit [limit 10000])
  (define queue (undo-queue 'undo wants?))
  (work* v (new-history queue limit) #f queue check limit))
;; Another value altogether, as when a file was opened: nothing of the old one can be undone.
(define (work-restart w v) (struct-copy work* w [value v] [history (new-history (work*-queue w) (work*-limit w))] [group #f]))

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
        (struct-copy work* w [value new] [group g]
                     [history (history-record (work*-history w) c old #:source author #:author author #:label label #:group mark #:time (current-seconds))])])]))
(define (work-pause w) (if (work*-group w) (struct-copy work* w [group #f]) w))

;; What was changed, as a kind of change that can say of two whether they have to do with one another.
(define (difference old new)
  (cond [(and (table? old) (table? new)) (apply keyed-change (for/list ([d (in-list (table-differences old new))]) (if (eq? none (caddr d)) (keyed-remove (car d)) (keyed-set (car d) (caddr d)))))]
        [(and (list? old) (list? new)) (list-changes-between old new)]
        [else (value-change old new)]))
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

;; What a history's move gives, put in place; or why it can't be done
(define (moved w history change otherwise)
  (cond
    [(not change) (otherwise)]
    [else
     (define-values (v _back) (change-apply change (work*-value w)))
     (define wrong (and (work*-check w) ((work*-check w) v)))
     (if wrong (off-because wrong) (struct-copy work* w [value v] [history history] [group #f]))]))
(define (work-undo w)
  (define h (work*-history w))
  (define-values (after change _) (history-undo h (work*-value w)))
  (moved w after change
         (lambda ()
           ;; a step that Undo wants may have nothing left to take back, since another's step stands in its place: that one is named
           (define mine (history-steps h #:queue (work*-queue w)))
           (define later (if (pair? mine) (undo-plan-dependents (history-undo-plan h (work*-value w) (car mine))) '()))
           (define id (or (history-obstacle h) (and (pair? later) (car later))))
           (off-because (if id (built-on h id) (word 'nothing-to-undo))))))
(define (work-redo w)
  (define-values (after change _) (history-redo (work*-history w) (work*-value w)))
  (moved w after change (lambda () (off-because (word 'nothing-to-redo)))))

;; Any step, whoever made it and whatever came after. 'with: what was built on it goes too.
(define (work-take-back w id #:dependents [dependents 'refuse])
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
    (work-step id (history-node-label h id) (history-node-author h id) (history-node-time h id))))

;; ---- actions ----------------------------------------------------------------------------------------

;; state: a signal of the work. move: puts another in its place, by a function from the old one; for a program that does more then
(define ((going id name keys go) state #:move [move (lambda (f) (signal-update! state f))])
  (action id (string-append "&" (word name)) #:keys keys
          #:enabled? (signal-map (lambda (w) (define r (go w)) (if (work? r) #t r)) state)
          #:run (lambda () (move (lambda (w) (define r (go w)) (if (work? r) r w))))))
(define work-undo-action (going 'undo 'undo '((meta #\z)) work-undo))
(define work-redo-action (going 'redo 'redo '((meta shift #\z)) work-redo))
