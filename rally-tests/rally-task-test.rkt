#lang racket/base
;; Slow work and events tied to a view (rally #140): subscribe! and task-view.
(require rackunit racket/list
         "../rally/private/tree/element-author.rkt" (only-in "../rally/private/tree/element.rkt" carry-state!) "../rally/private/tree/signal.rkt" "../rally/private/tree/invoker.rkt" "../rally/private/tree/subscribe.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/elements/signal-view.rkt" "../rally/private/elements/text.rkt"
         "../rally/private/controls/task-view.rkt" "../rally/private/host/headless.rkt" "../rally/private/host/native/driver.rkt" "../rally/private/host/native/test-backend.rkt" "../rally/private/theme/default.rkt" (only-in "../rally/private/entry/test-kit.rkt" wait-until) "threads.rkt")

(define (show . kids) (make-headless (apply column kids) #:theme light-theme))
(define (top hl) (root-element (headless-root hl)))
(define (take-out! el) (remove-child! (element-parent el) el))
;; Runs frames until (ok?), as a host's loop would while other threads post.
(define (frames-until hl ok?)
  (wait-until hl ok?))
(define-check (check-comes hl ok?) (check-not-exn (lambda () (frames-until hl ok?))))
;; Until every thread has done what it can, what it should not included.
(define (frames-after-others hl) (for ([_ 3]) (others-rest) (headless-frame! hl)))

;; ---- subscribe! -----------------------------------------------------------------------------------

(test-case "values reach the view in order, on the interface thread, while it is in a root"
  (define ch (make-channel)) (define heard '()) (define on '())
  (define el (subscribe! (text "log") ch (lambda (v) (set! heard (cons v heard)) (set! on (cons (current-thread) on)))))
  (check-false (sync/timeout 0.02 (channel-put-evt ch 'early)) "nobody listens for a view in no root")
  (define hl (show el (text "stays")))
  (define sender (thread (lambda () (for ([i (in-range 250)]) (channel-put ch i)))))
  (check-comes hl (lambda () (= (length heard) 250)))
  (check-equal? (reverse heard) (range 250))
  (check-equal? (remove-duplicates on) (list (current-thread)))
  (define p (top hl))
  (take-out! el) (headless-frame! hl)
  (check-false (sync/timeout 0.02 (channel-put-evt ch 'gone)))
  (append-child! p el) (headless-frame! hl)
  (channel-put ch 'back)
  (check-comes hl (lambda () (eq? (car heard) 'back))))

(test-case "what was taken as the view leaves is heard, and the rest is left where it was"
  (define ch (make-channel)) (define heard '())
  (define el (subscribe! (text "log") ch (lambda (v) (set! heard (cons v heard)))))
  (define hl (show el))
  (define sent 0)
  (define sender (thread (lambda () (for ([i (in-naturals)]) (channel-put ch i) (set! sent (add1 sent))))))
  (others-rest)                                      ; no frame runs: the interface thread is busy
  (check-true (<= 1 sent 101) "no more is taken than there is room for")
  (take-out! el) (headless-frame! hl)
  (others-rest)
  (check-equal? (length heard) sent)
  (check-equal? (reverse heard) (range sent))
  (kill-thread sender))

(test-case "#:once? hears one value, and no other when the view comes back"
  (define s (make-semaphore 5)) (define heard 0)
  (define el (subscribe! (text "log") s #:once? #t (lambda (_) (set! heard (add1 heard)))))
  (define hl (show el (text "stays")))
  (check-comes hl (lambda () (= heard 1)))
  (define p (top hl))
  (take-out! el) (headless-frame! hl) (append-child! p el)
  (frames-after-others hl)
  (check-equal? heard 1)
  (check-true (semaphore-try-wait? s)))

(test-case "an event that gives several values, or none, gives them all; a timer repeats"
  (define got '())
  (define el (subscribe! (text "a") (wrap-evt (make-semaphore 1) (lambda (_) (values 1 2))) #:once? #t
                         (lambda (a b) (set! got (list a b)))))
  (define ticks 0)
  (subscribe! el (guard-evt (lambda () (wrap-evt (alarm-evt (+ (current-inexact-milliseconds) 5)) void))) (lambda (_) (set! ticks (add1 ticks))))
  (define hl (show el))
  (check-comes hl (lambda () (and (equal? got '(1 2)) (>= ticks 3)))))

(test-case "a raise in the callback is reported and the next value heard; one in the event ends it"
  (define ch (make-channel)) (define heard '()) (define reports 0)
  (define (reporting thunk default _i) (with-handlers ([void (lambda (_) (set! reports (add1 reports)) default)]) (thunk)))
  (parameterize ([current-invoker reporting])
    (define el (subscribe! (text "log") (wrap-evt ch (lambda (v) (if (eq? v 'bad) (error "bad event") v)))
                           (lambda (v) (if (eq? v 'refused) (error "refused") (set! heard (cons v heard))))))
    (define hl (show el))
    (thread (lambda () (channel-put ch 'refused) (channel-put ch 'ok) (channel-put ch 'bad)))
    (check-comes hl (lambda () (= reports 2)))
    (check-equal? heard '(ok))
    (check-false (sync/timeout 0.02 (channel-put-evt ch 'more)))))

;; ---- task-view ------------------------------------------------------------------------------------

;; Shows an input's result, and says what is on screen.
(define (tasks input work #:keep-last? [keep #f])
  (task-view input work #:keep-last? keep
             #:pending (lambda () (inputs text-type "pending"))
             #:done (lambda (v) (inputs text-type (format "done ~a" v)))
             #:failed (lambda (e) (text (if (exn? e) (exn-message e) (format "raised ~a" e))))))
(define ((shows? v what)) (equal? (property (signal-view-child v) 'text) what))

(test-case "the pending view, then the result; another input cancels and starts again"
  (define input (signal 1)) (define gates (hash 1 (make-semaphore) 2 (make-semaphore) 3 (make-semaphore)))
  (define v (tasks input (lambda (i) (semaphore-wait (hash-ref gates i)) (* 10 i))))
  (define hl (show v))
  (headless-frame! hl)
  (check-true ((shows? v "pending")))
  (semaphore-post (hash-ref gates 1))
  (check-comes hl (shows? v "done 10"))
  (signal-set! input 2) (headless-frame! hl)
  (check-true ((shows? v "pending")))
  (signal-set! input 3)
  (semaphore-post (hash-ref gates 2)) (semaphore-post (hash-ref gates 3))
  (check-comes hl (shows? v "done 30"))
  (check-true (semaphore-try-wait? (hash-ref gates 2)) "the cancelled run never went on"))

(test-case "an answer already posted when the input changes is not shown"
  (define input (signal 1)) (define ran '())
  (define v (tasks input (lambda (i) i)))
  (define hl (show v))
  (others-rest)                                      ; 1 is finished and posted, and not yet seen
  (signal-set! input 2)
  (define seen '())
  (check-comes hl (lambda () (set! seen (cons (property (signal-view-child v) 'text) seen)) ((shows? v "done 2"))))
  (check-false (member "done 1" seen)))

(test-case "#:keep-last? keeps the last result until the next, but not over a failure"
  (define input (signal 1)) (define gate (make-semaphore 1))
  (define v (tasks input #:keep-last? #t (lambda (i) (semaphore-wait gate) (if (= i 3) (error "no three") i))))
  (define hl (show v))
  (check-comes hl (shows? v "done 1"))
  (signal-set! input 2) (headless-frame! hl)
  (check-true ((shows? v "done 1")))
  (semaphore-post gate)
  (check-comes hl (shows? v "done 2"))
  (signal-set! input 3) (semaphore-post gate)
  (check-comes hl (shows? v "no three"))
  (signal-set! input 4) (headless-frame! hl)
  (check-true ((shows? v "pending"))))

(test-case "whatever the work raises goes to #:failed"
  (define input (signal 'x))
  (define v (tasks input (lambda (i) (raise i))))
  (define hl (show v))
  (check-comes hl (shows? v "raised x")))

(test-case "leaving ends the work and what it opened; a view that comes back has its result, or starts again"
  (define input (signal 1)) (define gate (make-semaphore)) (define runs 0) (define port #f) (define worker #f)
  (define v (tasks input (lambda (i)
                           (set! runs (add1 runs)) (set! worker (current-thread))
                           (define-values (in out) (make-pipe))
                           (set! port (open-input-file (collection-file-path "base.rkt" "racket")))
                           (semaphore-wait gate) i)))
  (define hl (show v (text "stays")))
  (define p (top hl))
  (check-comes hl (lambda () port))
  (take-out! v) (headless-frame! hl)
  (check-true (port-closed? port))
  (check-true (thread-dead? worker))
  (check-equal? (signal-observer-count input) 1 "only the view's own computed signal, held weakly")
  (append-child! p v)
  (semaphore-post gate)
  (check-comes hl (shows? v "done 1"))
  (check-equal? runs 2)
  (check-true (port-closed? port) "what the work left open is closed when it ends")
  (take-out! v) (headless-frame! hl) (append-child! p v)
  (frames-after-others hl)
  (check-true ((shows? v "done 1")))
  (check-equal? runs 2))

(test-case "work that never pauses is cancelled too, and a process it runs"
  (define input (signal 'spin)) (define worker #f) (define child #f)
  (define v (tasks input (lambda (i)
                           (set! worker (current-thread))
                           (case i
                             [(spin) (let loop () (loop))]
                             [(process)
                              (define-values (p out in err) (subprocess #f #f #f (find-system-path 'exec-file) "-n" "-e" "(sleep 60)"))
                              (set! child p) (subprocess-wait p)]
                             [else i]))))
  (define hl (show v))
  (check-comes hl (lambda () worker))
  (define spinning worker)
  (signal-set! input 'process) (headless-frame! hl)
  (check-not-false (sync/timeout 5 spinning))
  (unless (eq? (system-type) 'windows)
    (check-comes hl (lambda () child))
    (signal-set! input 'last)
    (check-comes hl (shows? v "done last"))
    (check-not-false (sync/timeout 5 child))))

(test-case "an input that fails is reported, and the work runs when it recovers"
  (define n (signal 1)) (define reports 0)
  (define (reporting thunk default _i) (with-handlers ([void (lambda (_) (set! reports (add1 reports)) default)]) (thunk)))
  (define v (tasks (signal-map (lambda (x) (/ 6 x)) n) values))
  (parameterize ([current-invoker reporting])
    (signal-set! n 0)
    (define hl (show v))
    (headless-frame! hl)
    (check-true (positive? reports))
    (signal-set! n 2)
    (check-comes hl (shows? v "done 3"))
    (take-out! v) (headless-frame! hl)
    (check-equal? (signal-observer-count n) 1 "only the computed input")))

(test-case "what it is given is checked"
  (define ok (lambda _ (text "x")))
  (check-exn #rx"signal\\?" (lambda () (task-view 1 values #:pending ok #:done ok #:failed ok)))
  (check-exn #rx"any/c any/c" (lambda () (task-view (signal 1) (lambda () 1) #:pending ok #:done ok #:failed ok)))
  (check-exn #rx"required keyword: #:failed" (lambda () (task-view (signal 1) values #:pending ok #:done ok)))
  (check-exn #rx"for #:done" (lambda () (task-view (signal 1) values #:pending ok #:done (lambda () 1) #:failed ok))))

;; ---- the host's queue -----------------------------------------------------------------------------

(test-case "threads killed while they queue work leave the host's queue working"
  (define-values (b ctl) (make-test-backend))
  (for ([_ (in-range 300)])
    (define t (thread (lambda () (let loop () (native-host-queue! b void) ((native-host-after! b 60000 void)) (loop)))))
    (sleep 0) (kill-thread t))
  (check-not-false (sync/timeout 5 (thread (lambda () (native-host-queue! b void) ((native-host-after! b 1 void)))))))

(test-case "one made again (rally #151) shows what the one before did until its own run is there"
  (define input (signal 3)) (define go (make-semaphore))
  (define (view work)
    (task-view input work #:pending (lambda () (text "wait")) #:done (lambda (v) (text (format "~a" v))) #:failed (lambda (e) (text "failed"))))
  (define (said v) (property (signal-view-child v) 'text))
  (define old (view add1)) (define hl (show old))
  (check-comes hl (lambda () (equal? (said old) "4")))
  (define new (view (lambda (n) (semaphore-wait go) (* n 10))))
  (carry-state! old new)
  (define hl2 (show new))
  (frames-after-others hl2)
  (check-equal? (said new) "4")
  (semaphore-post go)
  (check-comes hl2 (lambda () (equal? (said new) "30"))))
