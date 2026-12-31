#lang racket/base
;; Signals (layer 1; docs/DESIGN.md §5): Rally's state. A signal is a value that tells what depends on
;; it when it changes. Views read signals; callbacks set them: data flows one way.
;;
;;   (signal v #:equal? same?)   a writable signal holding v; a value same? as the last is no change
;;   (signal-ref s)              its value now; inside a computed signal's thunk, a dependency too
;;   (signal-peek s)             its value now, and no dependency
;;   (signal-set! s v)           set a writable signal
;;   (signal-update! s f)        set it to (f value)
;;   (signal-post! s v)          set it from another thread: queued for the interface thread
;;   (computed thunk #:equal? same?)   a read-only signal: the thunk's value, made when it is read and
;;                               again only when a signal the thunk read has changed since
;;   (signal-map f s ...)        a read-only signal: (f (signal-ref s) ...), for the common case
;;   (signal-observe! s proc)    call (proc value) on each change; gives a procedure that stops it. It lasts until
;;                               that is called, or until nothing can change s any more: s need not be kept
;;   (with-transaction body ...) changes inside run their observers once, after the outermost
;;                               transaction ends: writable signals in the order they changed, then
;;                               computed ones in the order they were made
;;
;; No observer sees a half-made update (rally #775). Every call of a program's code through the invoker is a transaction (invoker.rkt), and
;; so is each event, queued thunk and timer of a host's loop: two signals that a callback sets are told of together, after it returns. An
;; observer is called through the invoker too, so what it sets is told once, after it. with-transaction is for code that nothing called
;; so: a program's first lines, a test. A callback that sets a signal and then reads what an observer keeps up to date reads the old state:
;; it reads the signal.
;;
;; How a change travels: dirtiness is pushed, values are pulled. Setting a signal marks everything
;; computed from it stale and computes nothing. Reading a stale signal first brings what it read
;; last time up to date, in the order it read them, and runs its thunk only when one of those has a
;; new version. So a computed signal runs at most once per change, never for a value nobody reads,
;; and never sees one source new and another old. same? cuts a change off: a recomputed value that is
;; the same keeps its version, and what depends on it does not run.
;;
;; Observers are an application's code, so each is called through the one invoker (invoker.rkt):
;; one that raises is reported, and the others still run.
;;
;; Who keeps what (rally #280): a computed signal keeps what it read. The other way, a signal keeps a computed one made
;; from it only while that one is held: while it has an observer, or something held is computed from it. So an observed
;; signal lives as long as what can change it, and one nobody observes is collected when the program lets go of it.
;;
;; An element property given a signal follows it (element.rkt's constructor binds it), so a view is
;; a function from signals to elements, and the store is whatever signals the application keeps.
;;
;; Threads: the signal graph belongs to the interface thread, once there is one: signal-ref, signal-peek, signal-set!, signal-update!,
;; signal-observe! and signal-observe-weakly! raise on any other (base/interface-thread.rkt; rally #780), since reading a computed signal
;; brings it up to date, which changes the graph. Another thread uses signal-post!, and the host runs what was posted
;; (run-posted-signals!) as one transaction at its loop's next turn; to read, it asks the interface thread (call-now), or is given the
;; value. Making a signal is any thread's: ids come from one counter that threads can share (base/ids.rkt).
(require (only-in "../base/site.rkt" with-place) "../base/contract.rkt" racket/list "owner.rkt" "invoker.rkt" "batch.rkt" "change-hooks.rkt" "../base/interface-thread.rkt" "../base/ids.rkt")
(define same/c (-> any/c any/c any/c))
(define settable/c (flat-named-contract "a signal made with signal, not a computed one," (lambda (v) (writable-signal? v))))
(provide
 with-transaction
 (contract-out
  [signal (->* (any/c) (#:name (or/c #f symbol? string?) #:equal? same/c) writable-signal?)]
  [signal? (-> any/c boolean?)]
  [writable-signal? (-> any/c boolean?)]
  [signal-ref (-> signal? any/c)]
  [signal-peek (-> signal? any/c)]
  [signal-set! (-> settable/c any/c void?) #:called (signal value)]
  [signal-update! (-> settable/c (-> any/c any/c) void?) #:called (signal update)]
  [signal-post! (-> writable-signal? any/c void?)]
  [computed (->* ((-> any/c)) (#:name (or/c #f symbol? string?) #:equal? same/c) signal?)]
  [signal-map (->* ((unconstrained-domain-> any/c) signal?) (#:equal? same/c) #:rest (listof signal?) signal?)]
  [signal-observe! (-> signal? (-> any/c any/c) (-> void?)) #:called (signal observer)]
  [signal-observe-weakly! (-> signal? (-> any/c any/c) (-> void?))]
  [call-with-transaction (-> (-> any) any)]
  ;; for a host: run what other threads posted, and hear when something is posted
  [run-posted-signals! (-> void?)]
  [set-signal-wake! (-> (-> any) void?)]
  [signals-posted-evt evt?]
  ;; for a host: in a computed signal, a thunk that is still heard reading in another parameterization
  [keep-reading (-> (-> any) (-> any))]
  ;; for tests: how many observers and computed signals hang on s
  [signal-observer-count (-> signal? exact-nonnegative-integer?)])
 ;; for weak observers (element.rkt, view.rkt): an observer that returns it is removed
 signal-drop)

;; version: a number that moves on when the value changes. observers: observer -> #t. dependents: computed signal -> #f,
;; or itself while it is held. The table's keys are weak and its values are not, so one that is its own value stays.
;; Each table is #f until first needed. holds: how many observers and held dependents hold it. id: signals in the order
;; they were made.
(struct sig ([value #:mutable] [version #:mutable] [observers #:mutable] [dependents #:mutable] [holds #:mutable] [name #:mutable] same? id)
  #:property prop:object-name (lambda (s) (sig-name s)))
;; reads: the signals the thunk read last time and the version each had, in the order it read them,
;; or #f before the first run. They are held strongly, so a chain of computed signals lives as long
;; as its end does. stale?: something it depends on may have changed. failure: #f, or a box of what
;; the thunk raised, which each reader gets. owner: whose code the thunk is (owner.rkt).
(struct derived sig (thunk owner [reads #:mutable] [stale? #:mutable] [failure #:mutable] [running? #:mutable]))
;; seen: the version it was last told, so a change is told once however notifications nest. holds?: whether it holds
;; the signal it observes. owner: whose code proc is.
(struct observer (proc owner id holds? [seen #:mutable] [on? #:mutable]))

(define fresh-id! next-id!)

(define (signal? v) (sig? v))
(define (writable-signal? v) (and (sig? v) (not (derived? v))))
(define (signal v #:name [name #f] #:equal? [same? equal?]) (sig v 0 #f #f 0 name same? (fresh-id!)))
(define (computed thunk #:name [name #f] #:equal? [same? equal?])
  (derived (void) 0 #f #f 0 name same? (fresh-id!) thunk (current-owner) #f #t #f #f))
(struct picked derived (source from))
(define (pick from source #:equal? [same? equal?])
  (picked (void) 0 #f #f 0 #f same? (fresh-id!) (lambda () (from (signal-ref source))) (current-owner) #f #t #f #f source from))
(define (signal-map f #:equal? [same? equal?] . ss)
  (computed (lambda () (apply f (map signal-ref ss))) #:equal? same?))

;; For the tools of a program that is being written, and for nobody else: the name of a definition, for one that was given none, and where a value
;; comes from
(module* tools #f (provide name-signal! signal-sources))
(define (name-signal! s name) (unless (sig-name s) (set-sig-name! s name)))
;; The writable signals that s has its value from, directly or not, as it last read them
(define (signal-sources s)
  (define seen (make-hasheq))
  (let walk ([s s])
    (unless (hash-ref seen s #f)
      (hash-set! seen s #t)
      (when (derived? s) (for ([r (in-list (or (derived-reads s) '()))]) (walk (car r))))))
  (filter writable-signal? (hash-keys seen)))

(define signal-drop (string->uninterned-symbol "signal-drop"))

(define (bump! s) (set-sig-version! s (add1 (sig-version s))))

;; ---- reading ----------------------------------------------------------------------------------------

;; While a computed signal's thunk runs, what it has read: signal -> version, and the order. What the thunk starts for later, such
;; as a timer or a window's events, runs with its parameters: by then versions is #f, and nothing is being read.
(struct tracker ([versions #:mutable] [order #:mutable]))
(define reading (make-parameter #f))
(define (reading-now) (let ([t (reading)]) (and t (tracker-versions t) t)))
(define (keep-reading thunk)
  (define t (reading))
  (lambda () (parameterize ([reading t]) (thunk))))

;; Runs thunk so that what it reads is no dependency of a computed signal whose thunk calls this
;; For the language (private/language/)
;;   (pick from source)   (from (signal-ref source)) as a computed signal, for a source that very many are computed from, each of which
;;                        most changes leave as it is, as the rows of a list are: asking one again costs a call of from and little
;;                        else. from is Rally's own: it reads no signal and does not raise
(module* language #f (provide without-reading reads-nothing? being-read? pick))
(define (without-reading thunk) (if (reading) (parameterize ([reading #f]) (thunk)) (thunk)))
(define (being-read?) (and (reading-now) #t))
;; Whether a computed signal read no signal when it last ran, and so will never have another value
(define (reads-nothing? s) (null? (or (derived-reads s) '(#f))))

(define (signal-ref s)
  (check-interface-thread 'signal-ref)
  (refresh! s)
  (define t (reading-now))
  (when (and t (not (hash-ref (tracker-versions t) s #f)))
    (hash-set! (tracker-versions t) s (sig-version s))
    (set-tracker-order! t (cons s (tracker-order t))))
  (value-of s))

(define (signal-peek s) (check-interface-thread 'signal-peek) (refresh! s) (value-of s))

;; For a host, whose windows say on any thread where they are and whether they are active: what a writable signal holds, with nothing
;; brought up to date and nothing depended on. A computed signal has no such reading (rally #780).
(module* host #f (provide writable-signal-value))
(define (writable-signal-value s) (sig-value s))

(define (value-of s)
  (define failure (and (derived? s) (derived-failure s)))
  (when failure (raise (unbox failure) #t))
  (sig-value s))

;; Brings s up to date. What its thunk raises is kept, not raised here.
(define (refresh! s)
  (when (derived? s)
    (when (derived-running? s)
      (raise-arguments-error 'signal-ref "a computed signal depends on itself" "signal" s))
    (when (derived-stale? s)
      (cond [(not (or (not (derived-reads s)) (ormap changed-since? (derived-reads s)))) (set-derived-stale?! s #f)]
            [(and (picked? s) (derived-reads s) (not (derived-failure s)) (not (failed? (picked-source s)))) (pick-again! s)]
            [else (recompute! s)]))))
(define (failed? s) (and (derived? s) (derived-failure s)))
;; What recompute! does for one that reads what it read before, whose source is up to date
(define (pick-again! s)
  (define source (picked-source s))
  (define v ((picked-from s) (sig-value source)))
  (set-derived-stale?! s #f)
  (set-derived-reads! s (list (cons source (sig-version source))))
  (unless ((sig-same? s) (sig-value s) v)
    (set-sig-value! s v)
    (bump! s)))
(define (changed-since? read)
  (refresh! (car read))
  (not (= (cdr read) (sig-version (car read)))))

(define (recompute! s)
  (define versions (make-hasheq))
  (define t (tracker versions '()))
  (define done? #f)
  (define-values (v failure)
    (dynamic-wind
     ;; not stale from here, so a change while the thunk runs marks it again
     (lambda () (set-derived-running?! s #t) (set-derived-stale?! s #f))
     (lambda ()
       (begin0
         ;; in a call that can be ended (invoker.rkt) a break ends the thunk alone, and is what a reader gets
         (with-handlers ([(lambda (e) (or (not (exn:break? e)) (innermost-call))) (lambda (e) (values (void) (box (with-place e))))])
           (values (parameterize ([reading t]) (interruptible (lambda () (run-as (derived-owner s) (derived-thunk s))))) #f))
         (set! done? #t)))
     ;; a break or a jump out leaves it to be computed again
     (lambda () (set-derived-running?! s #f) (set-tracker-versions! t #f) (unless done? (set-derived-stale?! s #t)))))
  (define first-run? (not (derived-reads s)))
  (define had-failed? (derived-failure s))
  (follow! s (for/list ([r (in-list (reverse (tracker-order t)))]) (cons r (hash-ref versions r))))
  (set-derived-failure! s failure)
  (when (or failure first-run? had-failed? (not ((sig-same? s) (sig-value s) v)))
    (set-sig-value! s v)
    (bump! s)))

;; s depends on exactly the signals of reads.
(define (follow! s reads)
  (define (among rs) (for/hasheq ([r (in-list rs)]) (values (car r) #t)))
  (define old (or (derived-reads s) '()))
  (define before (among old))
  (define now (among reads))
  (set-derived-reads! s reads)
  ;; what is new is held first, so that a source of both stays held throughout
  (for ([r (in-list reads)] #:unless (hash-ref before (car r) #f))
    (unless (sig-dependents (car r)) (set-sig-dependents! (car r) (make-weak-hasheq)))
    (hash-set! (sig-dependents (car r)) s (and (held? s) s))
    (when (held? s) (hold! (car r))))
  (for ([r (in-list old)] #:unless (hash-ref now (car r) #f))
    (hash-remove! (sig-dependents (car r)) s)
    (when (held? s) (let-go! (car r)))))

;; One more, or one fewer, observer or held dependent of s. What a held computed signal read holds it in turn, and is held.
(define (held? s) (positive? (sig-holds s)))
(define (hold! s)
  (define first? (not (held? s)))
  (set-sig-holds! s (add1 (sig-holds s)))
  (when (and first? (derived? s))
    (for ([r (in-list (or (derived-reads s) '()))])
      (hash-set! (sig-dependents (car r)) s s)
      (hold! (car r)))))
(define (let-go! s)
  (set-sig-holds! s (sub1 (sig-holds s)))
  (when (and (not (held? s)) (derived? s))
    (for ([r (in-list (or (derived-reads s) '()))])
      (hash-set! (sig-dependents (car r)) s #f)
      (let-go! (car r)))))

;; ---- changing ---------------------------------------------------------------------------------------

;; The transaction in progress is batch.rkt's: (pending-changes) is its table, the observed signals that changed, or may have -> the
;; order in which they did, or #f when there is none and a change is told at once.

(define (signal-set! s v)
  (check-interface-thread 'signal-set!)
  (unless ((sig-same? s) (sig-value s) v)
    (unbroken
     (in-step
      (define before (sig-value s))
      (set-sig-value! s v)
      (bump! s)
      (note-signal! s before v)
      (define p (pending-changes))
      (cond [p (mark! s p)]
            [else (let ([p (make-hasheq)]) (mark! s p) (settle! p))]))))
  (void))
(define (signal-update! s f) (signal-set! s (f (sig-value s))))

;; s changed: everything computed from it is stale, and the observed among them are to be told. A
;; signal already stale was marked by an earlier change, and so was all that depends on it.
(define (mark! s p)
  (when (observed? s) (hash-ref! p s (lambda () (hash-count p))))
  (when (sig-dependents s)
    (for ([d (in-list (hash-keys (sig-dependents s)))] #:unless (derived-stale? d))
      (set-derived-stale?! d #t)
      (mark! d p))))

;; Tells the observers of what changed. An observer may set signals: that change settles inside it.
(define (settle! p)
  (define-values (computeds writables) (partition derived? (hash-keys p)))
  (tell-all! (append (sort writables < #:key (lambda (s) (hash-ref p s))) (sort computeds < #:key sig-id))))

;; An observer that jumps out, or raises where the invoker lets it, ends the change that called it, but not what is still to be told:
;; a signal left out here would stay stale, and later changes would pass it by.
(define (tell-all! ss)
  (cond [(null? ss) (void)]
        [(null? (cdr ss)) (notify! (car ss))]
        [else
         (define left ss)
         (define (tell!)
           (unless (null? left)
             (define s (car left))
             (set! left (cdr left))
             (notify! s)
             (tell!)))
         (dynamic-wind void tell! (lambda () (tell-all! left)))]))

(define (notify! s)
  (refresh! s)
  ;; most of what a change may have reached is as it was
  (for ([o (in-list (if (for/and ([o (in-hash-keys (or (sig-observers s) (hasheq)))]) (= (observer-seen o) (sig-version s)))
                        '()
                        (sort (hash-keys (sig-observers s)) < #:key observer-id)))])
    ;; brought up to date for each: an observer before this one may have changed it again, and
    ;; then told this one too
    (refresh! s)
    (define failure (and (derived? s) (derived-failure s)))
    (unless (or (not (observer-on? o)) (= (observer-seen o) (sig-version s)))
      (set-observer-seen! o (sig-version s))
      (define answer
        ;; an observer's own reads are no dependency of a computed signal that set s
        (parameterize ([reading #f])
          (if failure
              (invoke (lambda () (raise (unbox failure))) (void) 'observer #f (derived-owner s) #f)
              (let ([v (sig-value s)]) (invoke (lambda () ((observer-proc o) v)) (void) 'observer #f (observer-owner o) #f
                                                ;; one that is Rally's own is no name for a report
                                                (and (observer-holds? o) (observer-proc o)))))))
      (when (eq? answer signal-drop) (stop! s o)))))

;; in a step of the record (changes.rkt): what the observers change follows the changes of their call
(set-settle! (lambda (p) (unbroken (in-step (settle! p)))))
(define (call-with-transaction thunk) (in-step (call-as-transaction thunk)))
(define-syntax-rule (with-transaction body ...) (call-with-transaction (lambda () body ...)))

;; ---- observing --------------------------------------------------------------------------------------

(define (observed? s) (and (sig-observers s) (positive? (hash-count (sig-observers s)))))

;; Bringing s up to date first makes a computed signal known to its sources, so their changes reach it.
;; One whose thunk raises is observed all the same, and heard of when it has a value again.
(define (signal-observe! s proc) (check-interface-thread 'signal-observe!) (observe! s proc #t))
;; For an observer that is a view's: it does not hold s. The procedure returned does, so whoever keeps that, or s, keeps
;; the observation. A view keeps it; when the view is dropped, its signals and what their thunks refer to, which may be
;; the view, can be collected, though nothing said stop.
(define (signal-observe-weakly! s proc) (check-interface-thread 'signal-observe-weakly!) (observe! s proc #f))
(define (observe! s proc holds?)
  (refresh! s)
  (unless (sig-observers s) (set-sig-observers! s (make-hasheq)))
  (define o (observer proc (current-owner) (fresh-id!) holds? (sig-version s) #t))
  (hash-set! (sig-observers s) o #t)
  (when holds? (hold! s))
  (lambda () (stop! s o)))
(define (stop! s o)
  (when (observer-on? o)
    (set-observer-on?! o #f)
    (hash-remove! (sig-observers s) o)
    (when (observer-holds? o) (let-go! s))))

(define (signal-observer-count s)
  (+ (if (sig-observers s) (hash-count (sig-observers s)) 0)
     (if (sig-dependents s) (length (hash-keys (sig-dependents s))) 0)))

;; ---- other threads ----------------------------------------------------------------------------------

;; What other threads posted, and the host's procedure that wakes its loop. One process has one interface thread, so
;; there is one box; swapped whole, it needs no lock. Signal -> (place . value): the last value posted, which is all that
;; anybody would hear of, so that a thread that posts faster than the loop looks costs it nothing (rally #320); place is
;; the order in which the signals were first posted to.
(define posted (box (hasheq)))
(define wake void)
(define (set-signal-wake! f) (set! wake f))
;; Ready while something is posted, for a loop that waits without a host's (rally/test). Taking what was posted empties
;; it first, so a post in between leaves it ready once too often, never once too few.
(define waiting (make-semaphore 0))
(define signals-posted-evt (semaphore-peek-evt waiting))

(define (signal-post! s v)
  (let loop ()
    (define old (unbox posted))
    (define before (hash-ref old s #f))
    (define place (if before (car before) (hash-count old)))
    (unless (box-cas! posted old (hash-set old s (cons place v))) (loop)))
  (semaphore-post waiting)
  (wake)
  (void))

(define (run-posted-signals!)
  (let empty () (when (semaphore-try-wait? waiting) (empty)))
  (define writes
    (let loop ()
      (define old (unbox posted))
      (if (box-cas! posted old (hasheq)) old (loop))))
  (unless (hash-empty? writes)
    (with-transaction
      (for ([w (in-list (sort (hash->list writes) < #:key cadr))]) (signal-set! (car w) (cddr w)))))
  (void))

(module+ test
  (require rackunit (submod ".." language))
  ;; Runs body with invoker.rkt's direct invoker, so a check that fails in an observer fails the test.
  (define-syntax-rule (direct body ...) (parameterize ([current-invoker direct-invoker]) body ...))

  (test-case "a diamond recomputes each signal once, and never sees a mixed state"
    (define runs 0) (define seen '())
    (define a (signal 1))
    (define b (signal-map add1 a))
    (define c (signal-map (lambda (v) (* 10 v)) a))
    (define d (computed (lambda ()
                          (set! runs (add1 runs))
                          (define x (signal-ref b)) (define y (signal-ref c))
                          (set! seen (cons (list x y) seen))
                          (list x y))))
    (define told '())
    (direct
     (signal-observe! d (lambda (v) (set! told (cons v told))))
     (signal-set! a 2) (signal-set! a 3))
    (check-equal? runs 3)
    (check-equal? seen '((4 30) (3 20) (2 10)))
    (check-equal? told '((4 30) (3 20))))

  (test-case "a computed signal nobody reads never runs"
    (define runs 0)
    (define a (signal 1))
    (define b (computed (lambda () (set! runs (add1 runs)) (signal-ref a))))
    (signal-set! a 2) (signal-set! a 3)
    (check-equal? runs 0)
    (check-equal? (signal-ref b) 3)
    (check-equal? (signal-ref b) 3)
    (check-equal? runs 1))

  (test-case "an equal value stops the change there"
    (define runs 0)
    (define n (signal 1))
    (define odd (signal-map odd? n))
    (define label (computed (lambda () (set! runs (add1 runs)) (if (signal-ref odd) "odd" "even"))))
    (check-equal? (signal-ref label) "odd")
    (signal-set! n 3)
    (check-equal? (signal-ref label) "odd")
    (check-equal? runs 1))

  (test-case "#:equal? decides what is a change"
    (define told 0)
    (define s (signal (list 1) #:equal? eq?))
    (signal-observe! s (lambda (_) (set! told (add1 told))))
    (signal-set! s (list 1))
    (check-equal? told 1)
    (signal-set! s (signal-ref s))
    (check-equal? told 1)
    (define m (signal-map (lambda (v) (list (length v))) s #:equal? eq?))
    (signal-observe! m (lambda (_) (set! told (add1 told))))
    (signal-set! s (list 2))
    (check-equal? told 3))

  (test-case "setting and updating return nothing, whether the value changes or not"
    (define s (signal 1))
    (check-equal? (list (signal-set! s 2) (signal-set! s 2) (signal-update! s add1) (signal-update! s values))
                  (list (void) (void) (void) (void))))

  (test-case "signal-peek reads without depending"
    (define runs 0)
    (define a (signal 1)) (define b (signal 10))
    (define c (computed (lambda () (set! runs (add1 runs)) (+ (signal-ref a) (signal-peek b)))))
    (check-equal? (signal-ref c) 11)
    (signal-set! b 20)
    (check-equal? (signal-ref c) 11)
    (check-equal? runs 1)
    (signal-set! a 2)
    (check-equal? (signal-ref c) 22))

  (test-case "an observer that raises does not stop the others"
    (define told '())
    (define s (signal 0))
    (signal-observe! s (lambda (_) (error "the first observer fails")))
    (signal-observe! s (lambda (v) (set! told (cons v told))))
    (parameterize ([current-invoker (lambda (thunk default i) (with-handlers ([void (lambda (_) default)]) (thunk)))])
      (signal-set! s 1))
    (check-equal? told '(1)))

  (test-case "an observer that sets the signal again: each hears each value at most once, the last one last"
    (define told '())
    (define s (signal 0))
    (direct
     (signal-observe! s (lambda (v) (when (= v 1) (signal-set! s 2))))
     (signal-observe! s (lambda (v) (set! told (cons v told))))
     (signal-set! s 1))
    (check-equal? told '(2)))

  (test-case "a transaction whose body raises still tells what it changed"
    (define told '())
    (define s (signal 0))
    (signal-observe! s (lambda (v) (set! told (cons v told))))
    (check-exn #rx"half way" (lambda () (with-transaction (signal-set! s 1) (error "half way"))))
    (check-equal? told '(1))
    (check-equal? (call-with-values (lambda () (with-transaction (values 1 2))) list) '(1 2)))

  ;; What a body or a thunk starts for later, as a host does it, with the parameters of who asked
  (define (for-later thunk)
    (define settings (current-parameterization))
    (lambda () (call-with-parameterization settings thunk)))
  (define (on-thread thunk)
    (define go (make-semaphore 0))
    (define t (thread (lambda () (semaphore-wait go) (thunk))))
    (lambda () (semaphore-post go) (thread-wait t)))

  (test-case "what a transaction's body started for later is told of its changes, and so is what comes after (#750)"
    (for ([later (list for-later on-thread)])
      (define told '())
      (define a (signal 0)) (define b (signal 0))
      (signal-observe! (signal-map add1 b) (lambda (v) (set! told (cons v told))))
      (define run! #f)
      (with-transaction
        (with-transaction (signal-set! a 1) (set! run! (later (lambda () (signal-set! b 1) (with-transaction (signal-set! b 2) (signal-set! b 3)))))))
      (run!)
      (signal-set! b 5)
      (check-equal? (reverse told) '(2 4 6))))

  (test-case "what is set after a transaction in the parameters that it had is told (#683)"
    (define a (signal 1))
    (define heard '())
    (signal-observe! a (lambda (v) (set! heard (cons v heard))))
    (define kept (with-transaction (signal-set! a 2) (current-parameterization)))
    (check-equal? heard '(2))
    (call-with-parameterization kept (lambda () (signal-set! a 3) (with-transaction (signal-set! a 4))))
    (check-equal? heard '(4 3 2)))

  (test-case "a transaction that is left by a jump tells what it changed, once"
    (define told '())
    (define s (signal 0))
    (signal-observe! (signal-map add1 s) (lambda (v) (set! told (cons v told))))
    (let/ec leave (with-transaction (signal-set! s 1) (signal-set! s 2) (leave)))
    (signal-set! s 5)
    (check-equal? (reverse told) '(3 6)))

  (test-case "an observer that jumps out or raises leaves nothing stale"
    (define (heard leave)
      (define told '()) (define out #f)
      (define s (signal 0))
      (define stop (signal-observe! (signal-map add1 s) (lambda (_) (leave out))))
      (for ([i 2]) (signal-observe! (signal-map (lambda (v) (+ i v)) s) (lambda (v) (set! told (cons v told)))))
      (direct (let/ec k (set! out k) (with-handlers ([void void]) (signal-set! s 1))))
      (stop)
      (signal-set! s 5)
      (reverse told))
    (check-equal? (heard (lambda (out) (out))) '(1 2 5 6))
    (check-equal? (heard (lambda (_) (error "the observer fails"))) '(1 2 5 6)))

  (test-case "what a thunk started for later reads for nobody"
    (define a (signal 1)) (define b (signal 1))
    (define run! #f) (define while-made #f) (define runs 0)
    (define c (computed (lambda ()
                          (set! runs (add1 runs))
                          (set! while-made (being-read?))
                          (set! run! (for-later (lambda () (signal-ref b) (being-read?))))
                          (signal-ref a))))
    (check-equal? (signal-ref c) 1)
    (check-true while-made)
    (check-false (run!))
    (signal-set! b 2)
    (check-equal? (list (signal-ref c) runs) '(1 1)))

  (test-case "what a thunk raises reaches each reader, and a later change recovers"
    (define a (signal 0))
    (define inverse (signal-map (lambda (v) (/ 1 v)) a))
    (define next (signal-map add1 inverse))
    (check-exn exn:fail:contract:divide-by-zero? (lambda () (signal-ref next)))
    (check-exn exn:fail:contract:divide-by-zero? (lambda () (signal-ref inverse)))
    (signal-set! a 2)
    (check-equal? (signal-ref next) 3/2))

  (test-case "a computed signal that reads itself is an error, not a loop"
    (define c (computed (lambda () (signal-ref c))))
    (check-exn #rx"depends on itself" (lambda () (signal-ref c))))

  ;; what is made in here is reachable only as the result says, whatever the compiler keeps in a frame
  (define (collect) (for ([_ 3]) (collect-garbage)))
  (define (no-inline f) (if (zero? (random 1)) (f) (void)))

  (test-case "an observer hears until it is stopped, whatever is collected and whoever keeps the signal"
    (define told '())
    (define n (signal 0))
    (define by-two (signal-map (lambda (v) (* 2 v)) n))
    ;; a chain, of which nothing is kept, and not what stops it either
    (no-inline (lambda () (signal-observe! (signal-map add1 (signal-map add1 n)) (lambda (v) (set! told (cons v told)))) (void)))
    (no-inline (lambda () (signal-observe! (signal-map - by-two) (lambda (v) (set! told (cons v told)))) (void)))
    (for ([v '(1 2 3)]) (collect) (signal-set! n v))
    (check-equal? told '(-6 5 -4 4 -2 3)))

  (test-case "stopping lets go of the signal and of all it was computed from"
    (define n (signal 0))
    (define (observed-chain observe!)
      (define first (signal-map add1 n))
      (define last (signal-map add1 first))
      (define stop (observe! last void))
      (values (make-weak-box first) (make-weak-box last) stop))
    (define-values (first last stop) (observed-chain signal-observe!))
    (collect)
    (check-true (and (weak-box-value first) (weak-box-value last) #t))
    (stop) (stop)
    (set! stop void)
    (collect)
    (check-equal? (list (weak-box-value first) (weak-box-value last) (signal-observer-count n)) '(#f #f 0))
    ;; an observer that returns signal-drop is stopped too
    (define-values (first2 last2 _2) (observed-chain (lambda (s f) (signal-observe! s (lambda (v) signal-drop)))))
    (signal-set! n 1)
    (set! _2 void)
    (collect)
    (check-equal? (list (weak-box-value first2) (weak-box-value last2) (signal-observer-count n)) '(#f #f 0))
    ;; a weak observer holds nothing but by what stops it
    (define-values (first3 last3 stop3) (observed-chain signal-observe-weakly!))
    (collect)
    (check-true (and (weak-box-value first3) (weak-box-value last3) #t))
    (stop3) (set! stop3 void)
    (define-values (first4 last4 _4) (observed-chain signal-observe-weakly!))
    (set! _4 void)
    (collect)
    (check-equal? (list (weak-box-value first3) (weak-box-value last4) (signal-observer-count n)) '(#f #f 0)))

  (test-case "a held signal holds what it reads now, and lets go of what it no longer reads"
    (define left? (signal #t))
    (define a (signal 'a0)) (define b (signal 'b0))
    (define told '())
    (define sides (vector (signal-map values a) (signal-map values b)))      ; what the thunk refers to
    (define stop
      (signal-observe! (computed (lambda () (signal-ref (vector-ref sides (if (signal-ref left?) 0 1)))))
                       (lambda (v) (set! told (cons v told)))))
    (collect) (signal-set! a 'a1)
    (collect) (signal-set! left? #f)
    (collect) (signal-set! b 'b1)
    (signal-set! a 'a2)
    (check-equal? told '(b1 b0 a1))
    (vector-fill! sides #f)
    (collect)
    (check-equal? (map signal-observer-count (list a b left?)) '(0 1 1))
    (stop) (set! stop void) (collect)
    (check-equal? (map signal-observer-count (list a b left?)) '(0 0 0)))

  (test-case "signals and their observers, with nothing outside that can change them, are collected"
    (define gone
      (no-inline (lambda ()
                   (define s (signal 0))
                   (signal-observe! (signal-map add1 s) void)
                   (make-weak-box s))))
    (collect)
    (check-false (weak-box-value gone)))

  (test-case "writes from other threads run together, on the thread that runs them"
    (define woken 0) (define told '())
    (define a (signal 0)) (define b (signal 0))
    (define both (signal-map list a b))
    (signal-observe! both (lambda (v) (set! told (cons v told))))
    (set-signal-wake! (lambda () (set! woken (add1 woken))))
    (thread-wait (thread (lambda () (signal-post! a 1) (signal-post! b 2))))
    (set-signal-wake! void)
    (check-equal? woken 2)
    (check-equal? (signal-ref a) 0 "nothing changes until the interface thread runs it")
    (run-posted-signals!)
    (check-equal? told '((1 2))))

  (test-case "of what is posted to a signal between two looks the last value counts; signals change in the order first posted to"
    (define told '()) (define (note! x) (lambda (v) (set! told (cons (cons x v) told))))
    (define a (signal 0)) (define b (signal 0)) (define c (signal 0))
    (for ([s (list a b c)] [x '(a b c)]) (signal-observe! s (note! x)))
    (for ([s (list b a c b a c)] [v '(1 2 3 4 5 0)]) (signal-post! s v))
    (run-posted-signals!)
    (check-equal? (reverse told) '((b . 4) (a . 5)) "c is as it was, so nobody is told")
    (run-posted-signals!)
    (check-equal? (length told) 2)))
