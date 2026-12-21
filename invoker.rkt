#lang racket/base
;; The callback invoker (layer 1; docs/DESIGN.md §11, rally #117): the one way Rally calls an
;; application's code. Actions, value callbacks (on-change, on-select), signal observers, timers,
;; deferred calls and dialog completions all go through invoke-callback, which hands the call to
;; the procedure current-invoker holds.
;;
;;   (invoke-callback #:default d proc arg ...)   what (proc arg ...) gives, or d when it raised
;;   current-invoker    a parameter: (thunk default -> any). It calls thunk, or does not, and answers
;;                      with its result or default. An application sets its own, to run callbacks as
;;                      their owner, with limits and deadlines.
;;   guarded-invoker    the default: catches every raise (a raised value that is no exception and a
;;                      break too), logs it to the rally topic at the error level, answers default
;;   direct-invoker     calls the thunk and lets a raise out: for a test that wants the error
;;
;; What it does not cover: procedures an application gives that compute a value for Rally (a
;; computed signal's thunk, an item source's label). Those raise to whoever asked for the value.
(require racket/contract/base)
(define invoker/c (-> (-> any) any/c any))
(provide
 (contract-out
  [invoker/c contract?]
  [current-invoker (parameter/c invoker/c)]
  [guarded-invoker invoker/c]
  [direct-invoker invoker/c]
  [invoke-callback (->* (procedure?) (#:default any/c) #:rest list? any)]))

(define-logger rally)

(define (guarded-invoker thunk default)
  (with-handlers ([void (lambda (e) (log-raise e) default)])
    (thunk)))

(define (direct-invoker thunk default) (thunk))

;; The message, and where it was raised when the exception says so. Building the text must not raise:
;; an exception's message and a value's printer are the application's.
(define (log-raise e)
  (define text
    (with-handlers ([void (lambda (_) "a raise that could not be printed")])
      (cond
        [(exn? e)
         (define out (open-output-string))
         (parameterize ([current-error-port out]) ((error-display-handler) (exn-message e) e))
         (get-output-string out)]
        [else (format "raised ~e" e)])))
  (log-rally-error "callback failed: ~a" text))

(define current-invoker (make-parameter guarded-invoker))

(define (invoke-callback #:default [default (void)] proc . args)
  ((current-invoker) (lambda () (apply proc args)) default))

(module+ test
  (require rackunit racket/logging)
  (define (logged thunk)
    (define seen '())
    (define result
      (with-intercepted-logging (lambda (v) (set! seen (cons (vector-ref v 1) seen))) thunk
        #:logger (current-logger) 'error 'rally))
    (cons result seen))

  (test-case "a callback's result comes back"
    (check-equal? (invoke-callback + 1 2) 3)
    (check-equal? (invoke-callback #:default 'd (lambda () 'v)) 'v))

  (test-case "every raise is caught and logged, and answers the default"
    (for ([raise-it (in-list (list (lambda () (error "boom")) (lambda () (raise 'boom))
                                   (lambda () (let/ec k (raise (exn:break "boom" (current-continuation-marks) k))))))])
      (define r (logged (lambda () (invoke-callback #:default 'd raise-it))))
      (check-equal? (car r) 'd)
      (check-equal? (length (cdr r)) 1)
      (check-regexp-match #rx"boom" (cadr r))))

  (test-case "an application's invoker is the one used"
    (define calls 0)
    (parameterize ([current-invoker (lambda (thunk default) (set! calls (add1 calls)) (thunk))])
      (check-equal? (invoke-callback string-append "a" "b") "ab"))
    (check-equal? calls 1)
    (parameterize ([current-invoker direct-invoker])
      (check-exn #rx"boom" (lambda () (invoke-callback (lambda () (error "boom"))))))))
