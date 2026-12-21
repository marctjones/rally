#lang racket/base
;; Signals (layer 1; design §7): Rally's state. A signal is a value that tells what depends on it
;; when it changes. Views read signals; callbacks set them: data flows one way.
;;
;;   (signal v)                  a writable signal holding v (equal? values are no change)
;;   (signal-ref s)              its value now
;;   (signal-set! s v)           set a writable signal
;;   (signal-update! s f)        set it to (f value)
;;   (computed thunk)            a read-only signal: the thunk's value, made again when a signal the
;;                               thunk read (with signal-ref) changes; it reads what it needs each time
;;   (signal-map f s ...)        a read-only signal: (f (signal-ref s) ...), for the common case
;;   (signal-observe! s proc)    call (proc value) on each change; gives a procedure that stops it
;;   (with-transaction body ...) changes inside run their observers once, after the outermost
;;                               transaction ends, in the order the signals changed: no observer sees
;;                               a half-made update (two fields that must agree are set together)
;;
;; An element property given a signal follows it (element.rkt's constructor binds it), so a view is
;; a function from signals to elements, and the store is whatever signals the application keeps.
;; Only writable signals can be set: a computed one is replaced at its sources' next change anyway.
(require racket/contract/base racket/list)
(provide
 with-transaction
 (contract-out
  [signal (->* (any/c) (#:name (or/c #f symbol? string?)) writable-signal?)]
  [signal? (-> any/c boolean?)]
  [writable-signal? (-> any/c boolean?)]
  [signal-ref (-> signal? any/c)]
  [signal-set! (-> writable-signal? any/c any/c)]
  [signal-update! (-> writable-signal? (-> any/c any/c) any/c)]
  [computed (-> (-> any/c) signal?)]
  [signal-map (->* ((unconstrained-domain-> any/c) signal?) #:rest (listof signal?) signal?)]
  [signal-observe! (-> signal? (-> any/c any/c) (-> void?))]
  [call-with-transaction (-> (-> any/c) any/c)]
  [signal-observer-count (-> signal? exact-nonnegative-integer?)])
 ;; for weak observers (element.rkt): an observer that returns it is removed
 signal-drop)

;; sources: #f for a writable signal; for a computed one, the signals it read last time, held so a
;; chain of computed signals lives as long as its end does.
(struct sig ([value #:mutable] [observers #:mutable] name [sources #:mutable])
  #:property prop:object-name (struct-field-index name))
(define (signal? v) (sig? v))
(define (writable-signal? v) (and (sig? v) (not (sig-sources v))))
(define (signal v #:name [name #f]) (sig v '() name #f))

(define signal-drop (string->uninterned-symbol "signal-drop"))

;; While a computed signal's thunk runs, the signals it reads.
(define reading (make-parameter #f))
(define (signal-ref s)
  (define r (reading))
  (when (and r (not (memq s (unbox r)))) (set-box! r (cons s (unbox r))))
  (sig-value s))

;; The pending changes of the transaction in progress: signals in the order they changed.
(define pending (make-parameter #f))

(define (notify! s)
  (define v (sig-value s))
  (define dropped
    (for/list ([p (in-list (reverse (sig-observers s)))] #:when (eq? (p v) signal-drop)) p))
  (unless (null? dropped)
    (set-sig-observers! s (filter (lambda (p) (not (memq p dropped))) (sig-observers s)))))

(define (signal-set! s v) (set-value! s v))
(define (set-value! s v)
  (unless (equal? v (sig-value s))
    (set-sig-value! s v)
    (define p (pending))
    (if p
        (unless (memq s (unbox p)) (set-box! p (cons s (unbox p))))
        (notify! s)))
  v)
(define (signal-update! s f) (set-value! s (f (sig-value s))))

(define (call-with-transaction thunk)
  (cond
    [(pending) (thunk)]
    [else
     (define p (box '()))
     (define result (parameterize ([pending p]) (thunk)))
     ;; observers may change signals again: each round runs outside the transaction
     (for ([s (in-list (reverse (unbox p)))]) (notify! s))
     result]))
(define-syntax-rule (with-transaction body ...) (call-with-transaction (lambda () body ...)))

(define (signal-observe! s proc)
  (set-sig-observers! s (cons proc (sig-observers s)))
  (lambda () (set-sig-observers! s (remq proc (sig-observers s)))))

;; A computed signal is held weakly by its sources, so one nobody keeps is dropped with its
;; observers. Each run of the thunk records what it read; the signal then observes exactly those.
(define (computed thunk)
  (define c (sig (void) '() #f '()))
  (define wb (make-weak-box c))
  (define (on-change _)
    (define c (weak-box-value wb))
    (if c (begin (run! c) (void)) signal-drop))
  (define (run! c)
    (define r (box '()))
    (define v (parameterize ([reading r]) (thunk)))
    (define now (reverse (unbox r)))
    (define before (sig-sources c))
    (for ([s (in-list before)] #:unless (memq s now))
      (set-sig-observers! s (remq on-change (sig-observers s))))
    (for ([s (in-list now)] #:unless (memq s before))
      (set-sig-observers! s (cons on-change (sig-observers s))))
    (set-sig-sources! c now)
    (set-value! c v))
  (parameterize ([reading #f]) (run! c))
  c)

(define (signal-map f . ss)
  (computed (lambda () (apply f (map signal-ref ss)))))

;; How many observers s has: for tests that nothing is left behind.
(define (signal-observer-count s) (length (sig-observers s)))
