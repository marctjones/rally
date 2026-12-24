#lang racket/base
;; Foreign callbacks (layer 3; docs/DESIGN.md §9, rally #117): the one way a host gives the OS a
;; Racket procedure to call. A foreign callback runs in atomic mode, on the OS's stack: a raise, or any
;; other escape, would leave through native frames, which no OS allows. So every callback made here
;; catches every raise (one that is no exception, and a break, too), logs it to the rally topic with
;; where the callback is written, and answers a default the OS can take.
;;
;;   (guarded default body ...)         the body's value, or default when it raised
;;   (callback-type ctype default)      a C function type, and what its callbacks answer when they raise
;;   (foreign-callback proc type)       a C function pointer that calls proc, guarded. The caller keeps
;;                                      the pointer for as long as the OS may call it.
;;
;; Objective-C classes and blocks are made by host/cocoa/ffi.rkt's define-callback-class and
;; completion-block, over guarded. rally-tests/rally-host-callbacks-test.rkt fails when a host uses
;; function-ptr, objc-block or define-objc-class anywhere else.
;;
;; A body still runs in atomic mode: it translates and queues, and must not block.
(require (rename-in racket/contract/base [-> c:->]) ffi/unsafe (for-syntax racket/base))
(provide guarded
         (contract-out
          [struct callback-type ([ctype ctype?] [default any/c])]
          [foreign-callback (c:-> procedure? callback-type? cpointer?)]))

(struct callback-type (ctype default))
(define-logger rally)

(define (call-guarded where default thunk)
  (with-handlers ([void (lambda (e)
                          (log-rally-error "foreign callback failed: ~a: ~a" where
                                           (if (exn? e) (exn-message e) (format "raised ~e" e)))
                          (default))])
    (thunk)))

(define-syntax (guarded stx)
  (syntax-case stx ()
    [(_ default body0 body ...)
     (let ([src (syntax-source stx)])
       (with-syntax ([where (format "~a:~a"
                                    (if (path? src) (let-values ([(base name dir?) (split-path src)]) name) src)
                                    (syntax-line stx))])
         #'(call-guarded where (lambda () default) (lambda () body0 body ...))))]))

;; pointer -> the procedure it calls, so holding the pointer holds the procedure
(define called (make-weak-hasheq))

(define (foreign-callback proc type)
  (define default (callback-type-default type))
  (define where (or (object-name proc) 'callback))
  (define (call . args) (call-guarded where (lambda () default) (lambda () (apply proc args))))
  (define p (function-ptr call (callback-type-ctype type)))
  (hash-set! called p call)
  p)

(module+ test
  (require rackunit racket/logging)
  (define-syntax-rule (quietly body ...)
    (let ([seen '()])
      (define r (with-intercepted-logging (lambda (v) (set! seen (cons (vector-ref v 1) seen))) (lambda () body ...)
                  #:logger (current-logger) 'error 'rally))
      (cons r seen)))
  (define _int->int (_fun _int -> _int))
  (define (call-through proc) ((cast (foreign-callback proc (callback-type _int->int -1)) _fpointer _int->int) 20))

  (test-case "a callback called from C gives its result"
    (check-equal? (call-through add1) 21))
  (test-case "a raise of any kind stays inside, is logged once and answers the default"
    (for ([bad (in-list (list (lambda (n) (error "boom")) (lambda (n) (raise 'boom))
                              (lambda (n) (let/ec k (raise (exn:break "boom" (current-continuation-marks) k))))))])
      (define r (quietly (call-through bad)))
      (check-equal? (car r) -1)
      (check-equal? (length (cdr r)) 1)
      (check-regexp-match #rx"boom" (cadr r))))
  (test-case "guarded names the place"
    (define r (quietly (guarded 'd (error "boom"))))
    (check-equal? (car r) 'd)
    (check-regexp-match #rx"callback.rkt:[0-9]+: boom" (cadr r)))
  (test-case "the pointer keeps the procedure"
    (define p (foreign-callback (lambda (n) (* n 2)) (callback-type _int->int -1)))
    (collect-garbage)
    (check-equal? ((cast p _fpointer _int->int) 4) 8)))
