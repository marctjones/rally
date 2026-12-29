#lang racket/base
;; Whose code runs (layer 1; docs/DESIGN.md section 5, "Views from other code"; rally #411, #461). A program that shows views made by
;; code it did not write gives each such part an owner, a value of its own to tell them apart. Without one it is the program's code.
;;
;;   (make-owner name #:custodian c #:limit ms)
;;       name       what the program calls it: any value, in reports
;;       custodian  what the owner's code runs under, so its threads end with it; a new one below the current one by default
;;       limit      how long one call of the owner's code may take on the interface thread before the watchdog ends it
;;                  (host/native/watchdog.rkt), in ms; #f, the default: as long as it takes
;;   (close-owner! o)          shuts its custodian down: Rally calls none of its code from then on. What it showed stays as it was last
;;   (current-owner)           the owner of the code that runs now, or #f
;;   (call-as-owner o thunk)   runs thunk as o's code: what it makes (elements, actions, observers, timers, threads) is o's
;;   (check-program who)       raises, in the name of who, where an owner's code runs: for what reaches past the owner's own view
;;
;; This is protection against mistakes and none against an attacker: all the code is in one process, and can require what it likes.
(require "../base/contract.rkt")
(provide prop:owned owned-owner owned-label owned-site shortest-limit
         (contract-out
          [owner? (-> any/c boolean?)]
          [make-owner (->* (any/c) (#:custodian custodian? #:limit (or/c #f (and/c real? positive?))) owner?)]
          [owner-name (-> owner? any/c)]
          [owner-custodian (-> owner? custodian?)]
          [owner-limit (-> owner? (or/c #f (and/c real? positive?)))]
          [owner-closed? (-> owner? boolean?)]
          [close-owner! (-> owner? void?)]
          [check-program (-> symbol? void?)])
         ;; without a contract: they are on the way of every call. The public one takes an owner only (call-as-owner)
         current-owner owner-behind run-as
         (contract-out [call-as-owner (-> owner? (-> any) any)]))

(struct owner (name custodian limit)
  #:property prop:custom-write (lambda (o port mode) (fprintf port "#<owner ~a>" (owner-name o))))

(define limits (make-weak-hasheq))   ; the owners that have a limit
(define (make-owner name #:custodian [c (make-custodian)] #:limit [limit #f])
  (define o (owner name c limit))
  (when limit (hash-set! limits o #t))
  o)
(define (owner-closed? o) (custodian-shut-down? (owner-custodian o)))
(define (close-owner! o) (custodian-shutdown-all (owner-custodian o)))
;; The shortest limit there is now, or #f: how often the watchdog has to look.
(define (shortest-limit)
  (for/fold ([least #f]) ([o (in-list (hash-keys limits))] #:unless (owner-closed? o))
    (if least (min least (owner-limit o)) (owner-limit o))))

;; What has an owner, an element or an action, says so with this property: (list its-owner its-label its-site), procedures of it.
;; Its site is where the program made it, or #f (base/site.rkt).
(define-values (prop:owned owned? owned-ref) (make-struct-type-property 'owned))
(define (owned-owner v) (and (owned? v) ((car (owned-ref v)) v)))
(define (owned-label v) (and (owned? v) ((cadr (owned-ref v)) v)))
(define (owned-site v) (and (owned? v) ((caddr (owned-ref v)) v)))

(define now (make-parameter #f))
(define (current-owner) (now))
;; Whether an owner's code set off what runs now, also where that is the program's code by now.
(define owner-behind (make-parameter #f))
;; The program's custodian, while an owner's code runs: the program's code that such code sets off runs under it.
(define program-custodian (make-parameter #f))
;; o: an owner, or #f for the program
(define (run-as o thunk)
  (cond
    [(eq? o (now)) (thunk)]
    [o (parameterize ([now o] [owner-behind #t] [program-custodian (or (program-custodian) (current-custodian))] [current-custodian (owner-custodian o)])
         (thunk))]
    [else (parameterize ([now #f] [current-custodian (program-custodian)] [program-custodian #f]) (thunk))]))
(define (call-as-owner o thunk) (run-as o thunk))

(define (check-program who)
  (when (now)
    (raise-arguments-error who "an owner's code cannot call this, since it reaches past the owner's own view" "owner" (owner-name (now)))))

(module+ test
  (require rackunit)
  (test-case "code runs as its owner, under its custodian, and what it sets off of the program's does not"
    (define mine (current-custodian))
    (define o (make-owner 'notes)) (define p (make-owner 'mail))
    (check-false (current-owner))
    (call-as-owner o
      (lambda ()
        (check-eq? (current-owner) o)
        (check-eq? (current-custodian) (owner-custodian o))
        (run-as #f (lambda () (check-false (current-owner)) (check-eq? (current-custodian) mine)))
        (call-as-owner p
          (lambda ()
            (check-eq? (current-custodian) (owner-custodian p))
            (run-as #f (lambda () (check-eq? (current-custodian) mine)))))))
    (check-false (current-owner)))
  (test-case "closing an owner ends its threads"
    (define o (make-owner 'notes))
    (define t (call-as-owner o (lambda () (thread (lambda () (sync never-evt))))))
    (check-false (owner-closed? o))
    (close-owner! o)
    (check-true (owner-closed? o))
    (check-true (thread-dead? t)))
  (test-case "what reaches past a view is the program's to call"
    (check-not-exn (lambda () (check-program 'quit!)))
    (check-exn #rx"^quit!: an owner's code cannot call this.*notes" (lambda () (call-as-owner (make-owner 'notes) (lambda () (check-program 'quit!))))))
  (test-case "the shortest limit is that of an owner that is not closed"
    (define a (make-owner 'a #:limit 50)) (define b (make-owner 'b #:limit 20))
    (check-equal? (shortest-limit) 20)
    (close-owner! b)
    (check-equal? (shortest-limit) 50)
    (close-owner! a)))
