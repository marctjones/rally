#lang racket/base
;; The turn at the clipboard (layer 3; rally #986). Another program may hold it for a moment, and Windows says nothing when it lets go. So
;; what asks for it is tried at once, and, while it is held, again and again on a thread of its own: the interface thread never waits.
;;
;;   (make-clip-line open! close!)   open!: takes the clipboard, -> whether it could; both run in atomic mode
;;   (clip-line-do! line job then)   job runs with the clipboard open, in atomic mode, and then (then what-it-gave) outside it: before this
;;                                   returns, or later on another thread. #f when the clipboard stayed busy for a second.
;;                                   What is asked first is done first, so that a paste gets what was copied before it
(require racket/contract/base ffi/unsafe/atomic (only-in "../../base/interface-thread.rkt" host-custodian))
(provide (contract-out [make-clip-line (-> (-> any/c) (-> any) clip-line?)]
                       [clip-line-do! (-> clip-line? (-> any/c) (-> any/c any) void?)]))

(define pause 0.01)          ; seconds between two tries
(define most-tries 100)

;; waiting: (cons job then) for each that has not had its turn, the first first. Changed in atomic mode
(struct clip-line (open! close! [waiting #:mutable]))
(define (make-clip-line open! close!) (clip-line open! close! '()))

;; -> a thunk that goes on after the job, or #f when the clipboard is busy
(define (attempt line ask)
  (define-values (job then) (values (car ask) (cdr ask)))
  (define got
    (call-as-atomic
     (lambda ()
       (and ((clip-line-open! line))
            (dynamic-wind void
                          (lambda () (box (with-handlers ([exn:fail? values]) (job))))
                          (clip-line-close! line))))))
  (and got (lambda ()
             (define v (unbox got))
             (when (exn:fail? v) (then #f) (raise v))
             (then v))))

(define (clip-line-do! line job then)
  (define ask (cons job then))
  (define on (and (null? (clip-line-waiting line)) (attempt line ask)))
  (cond
    [on (on)]
    [else
     (define first?
       (call-as-atomic (lambda () (begin0 (null? (clip-line-waiting line)) (set-clip-line-waiting! line (append (clip-line-waiting line) (list ask)))))))
     (when first? (parameterize ([current-custodian host-custodian]) (thread (lambda () (serve! line)))))])
  (void))

;; Until nobody waits. An ask keeps its place in the line until it is through, so that what comes meanwhile waits behind it.
(define (serve! line)
  (define ask (car (clip-line-waiting line)))
  (define on
    (let again ([left most-tries])
      (or (attempt line ask)
          (cond [(zero? left) (log-warning "rally win32: the clipboard stayed busy") (lambda () ((cdr ask) #f))]
                [else (sleep pause) (again (sub1 left))]))))
  (with-handlers ([exn:fail? (lambda (e) ((error-display-handler) (exn-message e) e))]) (on))
  (define more?
    (call-as-atomic (lambda () (set-clip-line-waiting! line (cdr (clip-line-waiting line))) (pair? (clip-line-waiting line)))))
  (when more? (serve! line)))

(module+ test
  (require rackunit)
  (define held? #f)
  (define open? #f)
  (define line (make-clip-line (lambda () (and (not held?) (not open?) (begin (set! open? #t) #t))) (lambda () (set! open? #f))))
  (define did '())
  (define (ask! name) (clip-line-do! line (lambda () (check-true open?) name) (lambda (v) (check-false open?) (set! did (cons v did)))))
  (define (until ok?) (for ([_ 500] #:break (ok?)) (sleep 0.01)))
  (test-case "a free clipboard is used before the call returns"
    (ask! 'a)
    (check-equal? did '(a)))
  (test-case "a busy one keeps nobody, and what was asked first is done first"
    (set! held? #t)
    (ask! 'b) (ask! 'c)
    (check-equal? did '(a))
    (sleep 0.05)
    (check-equal? did '(a))
    (set! held? #f)
    (ask! 'd)                ; free by now, and still the last
    (until (lambda () (= 4 (length did))))
    (check-equal? (reverse did) '(a b c d))
    (ask! 'e)
    (until (lambda () (= 5 (length did))))
    (check-equal? (car did) 'e))
  (test-case "one that stays busy is given up, and so is a job that raises"
    (set! held? #t)
    (ask! 'f)
    (until (lambda () (= 6 (length did))))
    (check-false (car did))
    (set! held? #f)
    (until (lambda () (null? (clip-line-waiting line))))
    (check-exn exn:fail? (lambda () (clip-line-do! line (lambda () (error "no")) (lambda (v) (set! did (cons (list v) did))))))
    (check-equal? (car did) '(#f))
    (check-false open?)))
