#lang racket/base
;; Observable state (layer 1; design §7, in gui-easy's vocabulary, approved §14 decision 3).
;;
;;   (obs v)                 a box that tells its observers when it changes (equal? values are no change)
;;   (obs-peek o)            its value now
;;   (:= o v)                set it
;;   (<~ o f)                set it to (f value)
;;   (~> o f)                a derived observable: (f value), updated when o changes
;;   (obs-combine f o ...)   a derived observable over several
;;   (obs-observe! o proc)   call (proc value) on each change; gives a procedure that stops it
;;   (with-transaction body ...)   changes inside run their observers once, after the outermost
;;                           transaction ends, in the order the observables changed: no observer
;;                           sees a half-made update (two fields that must agree are set together)
;;
;; An element property given an observable follows it (element.rkt's constructor binds it), so a
;; view is a function from observables to elements, and the store is whatever observables the
;; application keeps (one store: a hash of them, or one obs holding an immutable record).
(provide obs obs? obs-peek := <~ ~> obs-combine obs-observe! with-transaction call-with-transaction
         obs-derived? obs-drop obs-observer-count)

;; derived: #f, or the sources of one made by ~> or obs-combine, held so a chain of derived
;; observables lives as long as its end does. A derived observable is read-only: := on it is an
;; error, since its value is replaced at its sources' next change anyway.
(struct observable ([value #:mutable] [observers #:mutable] name derived))
(define (obs? v) (observable? v))
(define (obs v #:name [name #f]) (observable v '() name #f))
(define (obs-derived? o) (and (observable-derived o) #t))
;; An observer that returns obs-drop is removed: one that holds its target weakly returns it once
;; the target is gone.
(define obs-drop (string->uninterned-symbol "obs-drop"))
(define (obs-peek o) (observable-value o))

;; The pending changes of the transaction in progress: observables in the order they changed.
(define pending (make-parameter #f))

(define (notify! o)
  (define v (observable-value o))
  (define dropped
    (for/list ([p (in-list (reverse (observable-observers o)))] #:when (eq? (p v) obs-drop)) p))
  (unless (null? dropped)
    (set-observable-observers! o (filter (lambda (p) (not (memq p dropped))) (observable-observers o)))))

(define (:= o v)
  (when (observable-derived o)
    (raise-arguments-error ':= "a derived observable is read-only; change its sources" "observable" o))
  (set-value! o v))
(define (set-value! o v)
  (unless (equal? v (observable-value o))
    (set-observable-value! o v)
    (define p (pending))
    (if p
        (unless (memq o (unbox p)) (set-box! p (cons o (unbox p))))
        (notify! o)))
  v)
(define (<~ o f) (:= o (f (observable-value o))))

(define (call-with-transaction thunk)
  (cond
    [(pending) (thunk)]
    [else
     (define p (box '()))
     (define result (parameterize ([pending p]) (thunk)))
     ;; observers may change observables again: each round runs outside the transaction
     (for ([o (in-list (reverse (unbox p)))]) (notify! o))
     result]))
(define-syntax-rule (with-transaction body ...) (call-with-transaction (lambda () body ...)))

(define (obs-observe! o proc)
  (set-observable-observers! o (cons proc (observable-observers o)))
  (lambda () (set-observable-observers! o (remq proc (observable-observers o)))))

;; A derived observable is held weakly by its sources, so one nobody keeps is dropped with its observer.
(define (~> o f)
  (define d (observable (f (observable-value o)) '() #f (list o)))
  (define wb (make-weak-box d))
  (obs-observe! o (lambda (v) (define d (weak-box-value wb)) (if d (set-value! d (f v)) obs-drop)))
  d)
(define (obs-combine f . os)
  (define (now) (apply f (map observable-value os)))
  (define d (observable (now) '() #f os))
  (define wb (make-weak-box d))
  (for ([o (in-list os)])
    (obs-observe! o (lambda (_) (define d (weak-box-value wb)) (if d (set-value! d (now)) obs-drop))))
  d)

;; How many observers o has: for tests that nothing is left behind.
(define (obs-observer-count o) (length (observable-observers o)))
