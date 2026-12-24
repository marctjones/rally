#lang racket/base
;; The processes service on the system's own backend, the same checks on every OS, with Racket
;; itself as the child process; plus the test backend.
(require rackunit racket/os racket/port rally/platform/processes)

(define racket-exe
  (let ([p (find-system-path 'exec-file)])
    (if (complete-path? p) p (or (find-executable-path p) (path->complete-path p)))))
(define (racket-args expr) (list "-n" "-l" "racket/base" "-e" expr))

(test-case "this process is alive and holds memory"
  (check-true (process-alive? (getpid)))
  (define m (process-memory (getpid)))
  (check-true (and m (> m (* 1024 1024))) (format "resident size ~a" m)))

(test-case "a finished child is no longer alive and has no memory"
  (define w (launch-worker racket-exe (racket-args "(void)")))
  (define pid (worker-pid w))
  (check-equal? (worker-wait w) 0)
  (close-input-port (worker-stdout w))
  (close-output-port (worker-stdin w))
  (close-input-port (worker-stderr w))
  (check-false (process-alive? pid))
  (check-false (process-memory pid))
  (check-false (worker-memory-limited? w) "no limit was set"))

(test-case "a running child is alive"
  (define w (launch-worker racket-exe (racket-args "(sleep 30)")))
  (sleep 0.5)
  (check-true (process-alive? (worker-pid w)))
  (check-false (worker-memory-limited? w) "still running")
  (worker-kill! w)
  (worker-wait w)
  (check-false (process-alive? (worker-pid w))))

;; Racket starts in well under 300 MB on every OS; the greedy child asks for far more.
(define limit-mb 300)

(test-case "a worker under its memory limit finishes"
  (define w (launch-worker racket-exe (racket-args "(define v (make-bytes (* 10 1024 1024) 1)) (display \"done\")")
                           #:memory-limit limit-mb))
  (close-output-port (worker-stdin w))
  (define out (port->string (worker-stdout w)))
  (check-equal? (worker-wait w) 0 (port->string (worker-stderr w)))
  (check-equal? out "done")
  (check-equal? (worker-memory-limit w) limit-mb)
  (check-false (worker-memory-limited? w)))

(test-case "a worker that allocates past its memory limit is stopped"
  (define w (launch-worker racket-exe
                           (racket-args "(define v (make-bytes (* 1024 1024 1024) 1)) (sleep 30) (display \"done\")")
                           #:memory-limit limit-mb))
  (close-output-port (worker-stdin w))
  (define stopped (sync/timeout 60 (worker-subprocess w)))
  (check-not-false stopped "the worker was not stopped within 60 s")
  (unless stopped (worker-kill! w))
  (check-not-equal? (worker-wait w) 0)
  (check-equal? (port->string (worker-stdout w)) "")
  ;; Windows and macOS say why; Linux does where systemd runs the session
  (check-not-false (memq (worker-memory-limited? w) (if (eq? (system-type) 'unix) '(#t unknown) '(#t)))))

(test-case "the test backend records calls and answers as told"
  (define-values (b ctl) (make-test-processes-backend))
  (parameterize ([current-processes-backend b])
    (check-false (process-alive? 42))
    (set-test-processes-alive! ctl (lambda (pid) (= pid 42)))
    (set-test-processes-memory! ctl (lambda (pid) 1000))
    (check-true (process-alive? 42))
    (check-equal? (process-memory 42) 1000)
    (define w (launch-worker racket-exe (racket-args "(void)") #:memory-limit 5))
    (check-equal? (worker-wait w) 0 "the test backend sets no limit")
    (check-false (worker-memory-limited? w))
    (check-equal? (map car (test-processes-calls ctl)) '(alive? alive? memory launch))
    (check-equal? (list-ref (list-ref (test-processes-calls ctl) 3) 3) (* 5 1024 1024))
    (for-each (lambda (p) (and p (if (input-port? p) (close-input-port p) (close-output-port p))))
              (list (worker-stdout w) (worker-stdin w) (worker-stderr w)))))
