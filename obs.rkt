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
(provide obs obs? obs-peek := <~ ~> obs-combine obs-observe! with-transaction call-with-transaction)

(struct observable ([value #:mutable] [observers #:mutable] name))
(define (obs? v) (observable? v))
(define (obs v #:name [name #f]) (observable v '() name))
(define (obs-peek o) (observable-value o))

;; The pending changes of the transaction in progress: observables in the order they changed.
(define pending (make-parameter #f))

(define (notify! o)
  (define v (observable-value o))
  (for ([p (in-list (reverse (observable-observers o)))]) (p v)))

(define (:= o v)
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

(define (~> o f)
  (define d (obs (f (observable-value o))))
  (obs-observe! o (lambda (v) (:= d (f v))))
  d)
(define (obs-combine f . os)
  (define (now) (apply f (map observable-value os)))
  (define d (obs (now)))
  (for ([o (in-list os)]) (obs-observe! o (lambda (_) (:= d (now)))))
  d)
