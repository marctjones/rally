#lang racket/base
;; What an error says about whose code was at fault, and where that is (base/site.rkt, tree/fault.rkt, tree/owned-value.rkt, rally #667).
(void (putenv "RALLY_HOST" "headless"))
(require rackunit racket/contract/base racket/logging
         "../rally/main.rkt" "../rally/dev.rkt" "../rally/test.rkt" "../rally/element.rkt" "../rally/owners.rkt" "../rally-kit/failure-bar.rkt")

(define (place-of rx) (regexp (string-append rx ".*rally-fault-test[.]rkt:[0-9]+:[0-9]+")))
(define (logged thunk)
  (define seen '())
  (with-intercepted-logging (lambda (v) (set! seen (cons (vector-ref v 1) seen))) thunk #:logger (current-logger) 'error 'rally)
  (reverse seen))
(define (failing thunk) (let ([r (make-failure-log #:otherwise (lambda (thunk default _i) (with-handlers ([void (lambda (_) default)]) (thunk))))])
                          (parameterize ([current-invoker (failure-log-invoker r)]) (thunk))
                          (settle (make-headless (text "")))
                          (signal-peek (failure-log-failures r))))
(define (settle hl) (for ([_ 3]) (run-host-step!) (headless-frame! hl)))

(test-case "a constructor's error says where it was called, also of a control made of others"
  (check-exn (place-of "button: contract violation.*boolean[?].*called at: ") (lambda () (button "x" #:enabled? 3)))
  (check-exn (place-of "column: .*element[?].*called at: ") (lambda () (column (text "a") "b")))
  (check-exn (place-of "text-field: .*called at: ") (lambda () (text-field #:value 7)))
  (check-exn (place-of "called at: ") (lambda () (number-field 2 #:min 3 #:max 1)))
  (check-exn (place-of "number-field: called with a wrong number.*expected: 1\n  given: 0\n  called at: ") (lambda () (number-field #:step 2)))
  ;; the innermost call, not the one around it
  (define e (with-handlers ([exn:fail? values])
              (column
               (row #:gap "x"))))
  (define-values (inner) (cadr (regexp-match #rx"called at: .*:([0-9]+):15$" (exn-message e))))
  (check-true (and (string->number inner) #t)))

(test-case "an element knows where it was made, and one of Rally's own where what it is in was"
  (define f (number-field 3))
  (define at (car (element-sources f)))
  (check-regexp-match #rx"rally-fault-test" (format "~a" (srcloc-source at)))
  (check-equal? (srcloc-column at) 12)
  (for ([part (element-descendants f)])
    (check-equal? (element-sources part) (list at))))

(test-case "a report says where the control was made, or which procedure an observer is"
  (define b (button "Go" #:action (lambda () (error "boom"))))
  (define hl (make-headless b))
  (check-regexp-match (place-of "boom.*in: action of button at ") (apply string-append (logged (lambda () (click! (find hl #:name "Go")) (settle hl)))))
  (define s (signal 1))
  (define (told v) (car v))
  (signal-observe! s told)
  (check-regexp-match #rx"car.*in: observer told" (apply string-append (logged (lambda () (signal-set! s 2))))))

(test-case "a value that a control refuses is the fault of who set the signal"
  (define a (make-owner 'a)) (define b (make-owner 'b))
  (define s (signal "one"))
  (define shown (call-as-owner a (lambda () (text s))))
  (define hl (make-headless shown))
  (settle hl)
  (define (fault-when thunk) (map failure-fault (failing thunk)))
  (check-equal? (fault-when (lambda () (signal-set! s 1))) '(#f) "the program's, though the control is a's")
  (check-equal? (fault-when (lambda () (call-as-owner b (lambda () (signal-set! s 2))))) (list b))
  (check-equal? (fault-when (lambda () (call-as-owner a (lambda () (signal-set! s 3))))) (list a))
  (define said (apply string-append (logged (lambda () (call-as-owner b (lambda () (signal-set! s 4)))))))
  (check-regexp-match (place-of "made at: ") said)
  (check-regexp-match #rx"at fault: owner b" said)
  (check-regexp-match #rx"at fault: the program" (apply string-append (logged (lambda () (signal-set! s 5)))))
  (settle hl))   ; the signal holds the control weakly, so something has to hold it until here

(test-case "a value between the program and an owner's code: the side that broke the contract is named"
  (define o (make-owner "Notes"))
  (define given (value-for-owner o (-> string? string?) (lambda (s) (if (equal? s "bad") 7 s)) #:name 'look-up))
  (define taken (value-from-owner o (-> string? string?) (lambda (_) 7)))
  (define (fault thunk) (map failure-fault (failing (lambda () (invoke-callback #:owner o thunk)))))
  (check-equal? (given "a") "a")
  (check-equal? (fault (lambda () (given 1))) (list o))
  (check-equal? (fault (lambda () (given "bad"))) '(#f) "the program's own, in the owner's call")
  (check-equal? (map failure-fault (failing (lambda () (invoke-callback taken "a")))) (list o) "the owner's, in the program's call")
  (check-equal? (map failure-fault (failing (lambda () (invoke-callback taken 1)))) '(#f))
  (check-exn #rx"look-up.*blaming: #<owner Notes>" (lambda () (given 1)))
  (check-exn #rx"blaming: #<owner Notes>" (lambda () (value-from-owner o string? 1))))

(test-case "the bar names the one at fault"
  (define o (make-owner "Notes"))
  (define taken (value-from-owner o (-> string?) (lambda () 7)))
  (define f (car (failing (lambda () (invoke-callback taken)))))
  (check-regexp-match #rx"Notes" (failure-title f)))
