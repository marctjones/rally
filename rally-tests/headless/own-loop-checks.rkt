#lang racket/base
;; Rally's own loop (rally #365), run in its own process by rally-tests/rally-headless-host-test.rkt: the headless host, with its
;; loop on a thread of its own as a native host has, so this module's thread is a program's main thread, or its REPL.
(require rackunit racket/port "../../rally/private/windows/window.rkt" "../../rally/private/controls/simple.rkt" "../../rally/private/mechanisms/layout.rkt" "../../rally/private/theme/default.rkt"
         "../../rally/private/tree/signal.rkt" "../../rally/private/tree/invoker.rkt" "../../rally/private/runtime/root.rkt" "../../rally/private/tree/element-author.rkt" "../../rally/private/base/interface-thread.rkt"
         (only-in "../../rally/private/elements/text-field.rkt" text-field text-field-value))

(current-host-loop 'own)
(current-choice-answer (lambda (message buttons) 1))   ; the loop's thread has what this one had when it started
(check-false (interface-thread) "nothing runs before the first window")
(define count (signal 0))
(void (signal-set! count 1))
(define name (text-field ""))
(define w (open-window (column (text (signal-map number->string count)) name) #:title "own" #:theme light-theme))
(define loop (interface-thread))

;; ready once the loop has done all it was given before this
(define (settle) (call-now void))
(define (soon? ok?) (for/or ([_ 200]) (or (ok?) (begin (sleep 0.01) #f))))
(define elsewhere #rx"this thread is not the interface thread.*call-soon.*signal-post!")

(test-case "the window opens and shows by itself, while this thread is free"
  (check-pred thread? loop)
  (check-not-eq? loop (current-thread))
  (check-true (window? w))
  (define handle (car ((headless-control) 'windows)))
  (check-true (soon? (lambda () (pair? ((headless-control) 'presents handle))))))

(test-case "what changes the interface raises on this thread, and names what to do instead"
  (for ([change (list (lambda () (signal-set! count 2)) (lambda () (signal-update! count add1))
                      (lambda () (set-window-title! w "other")) (lambda () (window-resize! w 300 200))
                      (lambda () (focus! name)) (lambda () (window-run-frame! w)) (lambda () (window-to-front! w))
                      (lambda () (append-child! (window-content w) (text "more")))
                      (lambda () (remove-child! (window-content w) name))
                      (lambda () (set-property! name 'width 40)))])
    (check-exn elsewhere change))
  (check-equal? (call-now (lambda () (signal-peek count))) 1)
  (check-not-exn (lambda () (append-child! (column) (text "a tree nobody shows yet is its maker's")))))

(test-case "a signal is posted, and a thunk is given to the loop, at its next turn or while this thread waits"
  (signal-post! count 5)
  (settle)
  (check-equal? (call-now (lambda () (signal-peek count))) 5)
  (define on #f)
  (call-soon (lambda () (set! on (current-thread))))
  (settle)
  (check-eq? on loop)
  (check-eq? (call-now current-thread) loop)
  (check-equal? (call-with-values (lambda () (call-now (lambda () (values 1 2)))) list) '(1 2))
  (check-equal? (call-now (lambda () (call-now (lambda () 'nested)))) 'nested)
  (check-exn #rx"^what it raised$" (lambda () (call-now (lambda () (raise (exn:fail "what it raised" (current-continuation-marks))))))))

;; Threads that run on other processors: on ARM what they gave the loop was now and then lost (#511).
(test-case "nothing that another processor's thread gives the loop is lost, however often it does"
  (define given (signal 0))
  (define heard (make-semaphore 0))
  (define stop (call-now (lambda () (signal-observe! given (lambda (_) (semaphore-post heard))))))
  (define (in-time? t) (and (sync/timeout 60 t) #t))
  (define posts
    (thread #:pool 'own
            (lambda () (for ([n (in-range 1 50001)]) (signal-post! given n) (semaphore-wait heard)))))
  (check-true (in-time? posts) "each posted signal is set, with no other post after it")
  (define calls (thread #:pool 'own (lambda () (for ([n 50000]) (call-now void)))))
  (check-true (in-time? calls) "each call-now returns")
  (kill-thread posts) (kill-thread calls)
  (call-now stop))

(test-case "a caller that is broken off while it waits leaves nothing to run"
  (define gate (make-semaphore 0))
  (define ran? #f)
  (call-soon (lambda () (semaphore-wait gate)))
  (define t (thread (lambda () (with-handlers ([exn:break? void]) (call-now (lambda () (set! ran? #t)))))))
  (sleep 0.02)
  (break-thread t)
  (thread-wait t)
  (semaphore-post gate)
  (settle)
  (check-false ran?))

(test-case "a callback sees what this thread's parameters held when it gave the callback, set or parameterized"
  (define p (make-parameter 'at-first))
  (p 'set)
  (define (told) (call-now p))
  (check-eq? (told) 'set)
  (parameterize ([p 'around]) (check-eq? (told) 'around))
  (define seen #f)
  (define w2 (open-window (column) #:theme light-theme #:on-close (lambda () (set! seen (p)))))
  (p 'later)
  (headless-close-box! w2)
  (sync w2)
  (check-eq? seen 'set)
  (check-eq? (p) 'later))

(test-case "what a callback raises is reported, and the loop goes on"
  (define said (open-output-string))
  (parameterize ([current-invoker direct-invoker] [current-error-port said])
    (call-soon (lambda () (error "the callback failed")))
    (settle))
  (check-regexp-match #rx"the callback failed" (get-output-string said))
  (check-eq? (interface-thread) loop))

(test-case "a dialog is asked for, and waited for, on any thread"
  (define asked (make-semaphore 0))
  (define answer 'none)
  (ask-choice w "Which?" '("A" "B") (lambda (i) (set! answer i) (semaphore-post asked)))
  (check-not-false (sync/timeout 5 asked))
  (check-equal? answer 1)
  (check-equal? (wait-for-answer (lambda (done) (call-after 5 (lambda () (done 'here))))) 'here)
  (check-equal? (call-now (lambda () (wait-for-answer (lambda (done) (call-after 5 (lambda () (done 'nested))))))) 'nested))

(test-case "the program does not turn a loop that has a thread of its own"
  (check-exn #rx"a thread of its own" (lambda () (run-host-step!))))

(test-case "a custodian that is shut down closes its windows, and the loop goes on"
  (define c (make-custodian))
  (define-values (a b)
    (parameterize ([current-custodian c])
      (values (open-window (column) #:theme light-theme) (open-window (column) #:theme light-theme))))
  (window-close! b)
  (check-true (window-closed? b))
  (custodian-shutdown-all c)
  (check-eq? (sync/timeout 5 a) a)
  (check-false (window-closed? w))
  (check-exn #rx"custodian is shut down"
             (lambda () (parameterize ([current-custodian c]) (open-window (column) #:theme light-theme))))
  (check-eq? (call-now current-thread) loop))

(test-case "several threads may open windows, and wait-for-windows returns when the last has closed"
  (define opened (for/list ([i 5]) (make-channel)))
  (for ([ch (in-list opened)]) (thread (lambda () (channel-put ch (open-window (column) #:theme light-theme)))))
  (define all (cons w (map channel-get opened)))
  (check-true (andmap window? all))
  (define over (thread wait-for-windows))
  (for ([v (in-list (cdr all))]) (window-close! v))
  (check-false (sync/timeout 0.05 over))
  (window-close! w)
  (check-not-false (sync/timeout 5 over))
  (check-not-exn wait-for-windows "with none open it returns at once"))
