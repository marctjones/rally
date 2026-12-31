#lang racket/base
;; What a program did, step by step, for the person who writes it (layer 1; docs/DESIGN.md §11 "Stepping back"; rally #643).
;;
;;   (record-changes! on? #:most 200)   begins a record, or ends it and lets go of all in it. A program that is started as usual has none
;;   (change-steps)                     the steps, the oldest first     (changes-signal)   a signal that changes when they do
;;   (show-step! id)                    the signals get the values that they had after that step; (sub1 id) of the first is before all of them
;;   (shown-step)                       the id of the step whose state is shown: the last one's, or that of the one gone to
;;   (step-before) (step-after)         the id to give show-step! for one step back or forward, or #f; forward takes the newest that began here
;;
;; A step is what one call of the program's code changed (an action, a timer), or one change of a signal or one transaction outside of any, with all
;; that observers changed because of it. It has who was called, each signal with its value before and after, and the elements that followed.
;;
;; Nothing is lost by going back: that is a step too, with `went-to`, and a change after it goes on from there. Several goings in a row are one step.
;; Only signals go back. What reached outside (a saved file, a request), what an element keeps for itself, and what is inside a value that can be
;; changed in place stay as they are; the program's own observers are called as for any change. can-change-inside? marks the last.
;;
;; The record holds its signals and values, and elements weakly.
(require "../base/contract.rkt" racket/list "change-hooks.rkt" "signal.rkt" "invoker.rkt" "owner.rkt")
(provide
 unrecorded
 (contract-out
  [record-changes! (->* (any/c) (#:most exact-positive-integer?) void?)]
  [recording-changes? (-> boolean?)]
  [change-steps (-> (listof step?))]
  [changes-signal signal?]
  [clear-changes! (-> void?)]
  [show-step! (-> exact-nonnegative-integer? boolean?)]
  [shown-step (-> (or/c #f exact-nonnegative-integer?))]
  [step-before (-> (or/c #f exact-nonnegative-integer?))]
  [step-after (-> (or/c #f exact-nonnegative-integer?))]
  [step? (-> any/c boolean?)]
  [step-id (-> step? exact-positive-integer?)]
  [step-cause (-> step? (or/c #f string?))]
  [step-name (-> step? (or/c #f symbol?))]
  [step-element (-> step? any/c)]
  [set-unrecorded-elements! (-> (-> any/c any/c) void?)]
  [step-went-to (-> step? (or/c #f exact-nonnegative-integer?))]
  [step-changes (-> step? (listof change?))]
  [step-followers (-> step? (listof (cons/c any/c (listof symbol?))))]
  [change? (-> any/c boolean?)]
  [change-signal (-> change? signal?)]
  [change-old (-> change? any/c)]
  [change-new (-> change? any/c)]
  [can-change-inside? (-> any/c (or/c boolean? 'unknown))]))

;; cause: what was called, in words, or #f; name: as a symbol. element*: a weak box of the element it was called for, or of #f. changes*: the newest first, one for each
;; signal. followers*: (cons weak-box names), the newest first
(struct step (id cause name element* [went-to #:mutable] [changes* #:mutable] [followers* #:mutable]))
(struct change (signal old [new #:mutable]))
(define followers-kept 200)

(define recording? #f)
(define most 200)                ; not counting the goings, so that going back pushes nothing out
(define steps '())              ; the newest first
(define last-call (make-weak-box #f))     ; the outermost call that the last step was made in
(define next-id 1)
(define changes-signal (computed (lambda () (signal-ref tick)) #:name 'changes))
(define (recording-changes?) recording?)
(define (change-steps) (reverse steps))
(define (step-element s) (weak-box-value (step-element* s)))
(define (step-changes s) (reverse (step-changes* s)))
(define (step-followers s)
  (for*/list ([f (in-list (reverse (step-followers* s)))] [el (in-value (weak-box-value (car f)))] #:when el) (cons el (reverse (cdr f)))))

(define (record-changes! on? #:most [n 200])
  (check-program 'record-changes!)
  (set! most n)
  (unless (eq? recording? (and on? #t))
    (set! recording? (and on? #t))
    (if on? (set-change-hooks! in-one-step note-signal note-element) (set-change-hooks! #f #f #f))
    (clear-changes!))
  (void))
(define (clear-changes!) (set! steps '()) (tell!) (void))

;; ---- what is not the program's ----------------------------------------------------------------------

;; What a tool that shows the record changes: in (unrecorded body ...), and in calls for the elements that it says are its own.
(define ours? (lambda (_el) #f))
(define (set-unrecorded-elements! ?) (set! ours? ?))
(define ignoring? #f)
(define-syntax-rule (unrecorded body ...) (call-unrecorded (lambda () body ...)))
(define (call-unrecorded thunk)
  (define was ignoring?)
  (dynamic-wind (lambda () (set! ignoring? #t)) thunk (lambda () (set! ignoring? was))))

(define tick (signal 0))
(define (tell!) (unrecorded (signal-update! tick add1)))

;; ---- recording --------------------------------------------------------------------------------------

;; open: #f outside of a step; else a box of the step, or of #f until something has changed in it
(define open #f)
(define (outermost-call)
  (let up ([c (innermost-call)]) (cond [(not c) #f] [(call-outer c) => up] [else c])))

(define (tools-call?)
  (define c (outermost-call))
  (define el (and c (invocation-element (call-invocation c))))
  (and el (ours? el)))

(define (in-one-step thunk)
  (cond
    [(or open ignoring?) (thunk)]
    [(and (not going) (tools-call?)) (call-unrecorded thunk)]
    [else
     (define mine (box #f))
     (dynamic-wind
      (lambda () (set! open mine))
      thunk
      (lambda () (set! open #f) (when (unbox mine) (tell!))))]))

(define (note-signal s before after)
  (unless ignoring?
    (define st (this-step!))
    (define known (findf (lambda (c) (eq? (change-signal c) s)) (step-changes* st)))
    (if known (set-change-new! known after) (set-step-changes*! st (cons (change s before after) (step-changes* st))))))

(define (note-element el what)
  ;; what the observers do when a call's transaction ends follows the step of that call's changes (rally #775)
  ;; the tool's own elements hear of a step in the same transaction as the program's, so they are told apart here
  (define st (and open (not ignoring?) (not (ours? el)) (or (unbox open) (let ([st (step-of-this-call)]) (when st (set-box! open st)) st))))
  (when st
    (define fs (step-followers* st))
    (define known (findf (lambda (f) (eq? (weak-box-value (car f)) el)) fs))
    (cond
      [known (unless (memq what (cdr known))
               (set-step-followers*! st (cons (list* (car known) what (cdr known)) (remq known fs))))]
      [(< (length fs) followers-kept) (set-step-followers*! st (cons (list (make-weak-box el) what) fs))])))

;; The last step, where it is of the call in progress or of the going back in progress, else #f
(define (step-of-this-call)
  (define c (outermost-call))
  (define last-one (and (pair? steps) (car steps)))
  (cond
    [(and going last-one (step-went-to last-one)) last-one]
    [(and c last-one (not going) (not (step-went-to last-one)) (eq? c (weak-box-value last-call))) last-one]
    [else #f]))

;; The step that is open; the last one again for another change by the same call
(define (this-step!)
  (define b (or open (box #f)))
  (or (unbox b)
      (let ()
        (define c (outermost-call))
        (define st
          (cond
            [(step-of-this-call)]
            [else
             (define i (and c (call-invocation c)))
             (define new (step next-id (and i (invocation->string i)) (and i (or (invocation-name i) (invocation-kind i))) (make-weak-box (and i (invocation-element i))) going '() '()))
             (set! last-call (make-weak-box c))
             (set! next-id (add1 next-id))
             (set! steps (cons new (if (and (not going) (>= (count (lambda (s) (not (step-went-to s))) steps) most)) (drop-right steps 1) steps)))
             new]))
        (when going (set-step-went-to! st going))
        (set-box! b st)
        st)))

;; ---- going back -------------------------------------------------------------------------------------

(define going #f)               ; the id that show-step! goes to, while it does
(define (shown-step) (and (pair? steps) (or (step-went-to (car steps)) (step-id (car steps)))))
;; The state that step id left: its own, or the one that it went to
(define (state-of id)
  (define s (for/first ([s (in-list steps)] #:when (= (step-id s) id)) s))
  (or (and s (step-went-to s)) id))
(define (first-state) (sub1 (step-id (last steps))))
;; A step began from the state before it, which after a going is not that of the step listed before it. So the steps are a tree, as an undo's are:
;; forward goes where the newest step from here went.
(define (step-before)
  (define now (shown-step))
  (define to (and now (> now (first-state)) (state-of (sub1 now))))
  (and to (>= to (first-state)) to))     ; what a going went to may have left the record
(define (step-after)
  (define now (shown-step))
  (and now (for/first ([s (in-list steps)] #:when (and (not (step-went-to s)) (eqv? (state-of (sub1 (step-id s))) now))) (step-id s))))

;; What the signals had after step id: walked back from now
(define (state-after id)
  (for*/fold ([state (hasheq)]) ([s (in-list steps)] #:when (> (step-id s) id) [c (in-list (step-changes* s))])
    (hash-set state (change-signal c) (change-old c))))

;; -> whether there is such a state in the record
(define (show-step! id)
  (check-program 'show-step!)
  (define to (state-of id))
  (cond
    [(or (null? steps) (not (<= (first-state) id (step-id (car steps))))) #f]
    [(eqv? to (shown-step)) #t]
    [else
     (define state (state-after id))
     (define (set-all!) (with-transaction (for ([(s v) (in-hash state)]) (signal-set! s v))))
     (dynamic-wind
      (lambda () (set! going to))
      (lambda ()
        (in-one-step
         (lambda ()
           (this-step!)
           (set-all!)
           ;; an observer of the program's may have set one of them again
           (set-all!))))
      (lambda () (set! going #f)))
     #t]))

;; ---- what cannot be brought back --------------------------------------------------------------------

;; Whether something in v can be changed in place, so that the record has it as it is now and not as it was; 'unknown when a struct in it is opaque.
;; A mutable string is not counted, since most of those that string-append gives are never changed. It looks at so many parts and no more.
(define parts-looked-at 2000)
;; What was there when this was loaded sees into the structs of a program run with rally/live, which are made under an inspector below it.
(define tools-inspector (current-inspector))
(define (can-change-inside? v) (parameterize ([current-inspector tools-inspector]) (changeable? v)))
(define (changeable? v)
  (define seen (make-hasheq))
  (define unknown? #f)
  (or (let/ec return
        (let look ([v v])
          (unless (or (hash-ref seen v #f) (>= (hash-count seen) parts-looked-at))
            (define (looked mutable?) (when mutable? (return #t)) (hash-set! seen v #t))
            (cond
              [(pair? v) (looked #f) (look (car v)) (look (cdr v))]
              [(vector? v) (looked (not (immutable? v))) (for ([x (in-vector v)]) (look x))]
              [(box? v) (looked (not (immutable? v))) (look (unbox v))]
              [(hash? v) (looked (not (immutable? v))) (for ([(k x) (in-hash v)]) (look k) (look x))]
              [(struct? v) (looked #f) (look-into v look (lambda () (return #t)) (lambda () (set! unknown? #t)))]
              ;; an opaque struct is no struct? to who may not look into it
              [(not (or (number? v) (symbol? v) (boolean? v) (char? v) (string? v) (bytes? v) (null? v) (void? v) (keyword? v) (procedure? v) (path? v)
                        (regexp? v) (byte-regexp? v) (eof-object? v)))
               (set! unknown? #t)]
              [else (void)])))
        #f)
      (and unknown? 'unknown)))
(define (look-into v look mutable! unknown!)
  (define-values (type skipped?) (struct-info v))
  (when (or skipped? (not type)) (unknown!))
  (let up ([type type])
    (when type
      (define-values (_name own _auto ref _set immutables super skipped?) (struct-type-info type))
      (when (< (length immutables) own) (mutable!))
      (for ([k (in-range own)]) (look (ref v k)))
      (when skipped? (unknown!))
      (up super))))
