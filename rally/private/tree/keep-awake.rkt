#lang racket/base
;; Keeping the display on, or only the computer awake, while the person watches and touches nothing (layer 1; rally #494): a film, a
;; show of slides, a long task.
;;
;;   (keep-awake! #:reason "Showing slides" #:display? #t)   -> an awake, or #f when the desktop has no way to do it
;;       reason: what the system tells the person who asks why. display? #f: the display may go off, and the computer goes on
;;   (let-sleep! a)              ends it. So does the end of the custodian it was made under, and of the program
;;   (host-offers? 'keep-awake)
;;
;; A host service (tree/service.rkt): a keeper, made of
;;   (hold! reason display?) -> a thunk that ends the hold, or #f: none was made. The thunk may be called in atomic mode
;;   (offered?)
(require racket/contract/base (only-in ffi/unsafe/custodian register-custodian-shutdown unregister-custodian-shutdown) "service.rkt")
(provide
 (contract-out
  [keep-awake! (->* (#:reason string?) (#:display? boolean?) (or/c #f awake?))]
  [let-sleep! (-> (or/c #f awake?) void?)]
  [awake? (-> any/c boolean?)]
  [make-keeper (->* ((-> string? boolean? (or/c #f (-> any)))) ((-> boolean?)) keeper?)]
  [memory-keeper (-> keeper?)]
  [keeper? (-> any/c boolean?)]
  [headless-kept-awake (-> (listof (list/c string? (or/c 'display 'computer))))]))

;; held: the awakes that hold, the newest first
(struct keeper (hold! offered? [held #:mutable])
  #:property prop:host-service (lambda (k) (and ((keeper-offered? k)) 'keep-awake)))
(define (make-keeper hold! [offered? (lambda () #t)]) (keeper hold! offered? '()))
(define (memory-keeper) (make-keeper (lambda (reason display?) void)))

;; registration: the custodian's, or #f before there is one
(struct awake (keeper reason display? end! [registration #:mutable]))

(define (keep-awake! #:reason reason #:display? [display? #t])
  (define k (host-service keeper? #:start? #t))
  (define end! (and k ((keeper-offered? k)) ((keeper-hold! k) reason display?)))
  (cond
    [end!
     (define a (awake k reason display? end! #f))
     (set-keeper-held! k (cons a (keeper-held k)))
     (set-awake-registration! a (register-custodian-shutdown a end-now!))
     a]
    [else #f]))
(define (end-now! a)
  (define k (awake-keeper a))
  (when (memq a (keeper-held k))
    (set-keeper-held! k (remq a (keeper-held k)))
    ((awake-end! a)))
  (void))
(define (let-sleep! a)
  (when a
    (define registration (awake-registration a))
    (when registration (unregister-custodian-shutdown a registration))
    (end-now! a))
  (void))

;; The headless host: why the display or the computer is kept awake now, the oldest first
(define (headless-kept-awake)
  (define k (host-service keeper?))
  (if k
      (for/list ([a (in-list (reverse (keeper-held k)))]) (list (awake-reason a) (if (awake-display? a) 'display 'computer)))
      '()))
