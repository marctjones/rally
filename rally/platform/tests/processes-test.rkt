#lang racket/base
;; The processes service on the system's own backend, the same checks on every OS, with Racket
;; itself as the child process; plus the test backend.
(require rackunit racket/hash racket/os racket/port rally/platform/processes)

(define racket-exe
  (let ([p (find-system-path 'exec-file)])
    (if (complete-path? p) p (or (find-executable-path p) (path->complete-path p)))))
(define (close-ports! w) (close-output-port (worker-stdin w)) (close-input-port (worker-stdout w)) (close-input-port (worker-stderr w)))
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

;; What clears up after a worker must not touch the code that the worker ended with, however close behind it comes
(test-case "a worker's own exit code is kept, each time"
  (define (codes how-many command args . limit)
    (define workers (for/list ([_ how-many]) (launch-worker command args #:memory-limit (and (pair? limit) (car limit)))))
    (for/fold ([seen (hash)]) ([w workers])
      (close-output-port (worker-stdin w))
      (begin0 (hash-update seen (worker-wait w) add1 0)
              (close-input-port (worker-stdout w)) (close-input-port (worker-stderr w)))))
  (define args (racket-args "(exit 7)"))
  (check-equal? (for/fold ([seen (hash)]) ([_ 10]) (hash-union seen (codes 8 racket-exe args 300) #:combine +)) (hash 7 80))
  (check-equal? (for/fold ([seen (hash)]) ([_ 5]) (hash-union seen (codes 8 racket-exe args) #:combine +)) (hash 7 40))
  (when (eq? (system-type) 'windows)
    (define cmd (find-executable-path "cmd.exe"))
    (check-equal? (for/fold ([seen (hash)]) ([_ 40]) (hash-union seen (codes 10 cmd '("/c" "exit 7") 300) #:combine +)) (hash 7 400))))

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
  ;; every system says why, but systemd does so only from version 253 on
  (check-not-false (memq (worker-memory-limited? w) (if (eq? (system-type) 'unix) '(#t unknown) '(#t)))))

;; A program with a garbage collector or a compiler of its own reserves far more than it uses (#660). Windows counts what is committed
(unless (eq? (system-type) 'windows)
  (define (reserving megabytes then)
    (define PROT_READ+WRITE 3)
    (define MAP_PRIVATE+ANONYMOUS (if (eq? (system-type) 'macosx) #x1002 #x22))
    (define expression
      `(let ()
         (define mmap (get-ffi-obj "mmap" #f (_fun _intptr _size _int _int _int _int64 -> _intptr)))
         (define at (mmap 0 ,(* megabytes 1024 1024) ,PROT_READ+WRITE ,MAP_PRIVATE+ANONYMOUS -1 0))
         (when (= at -1) (exit 3))
         ,then))
    (define w (launch-worker racket-exe (list "-n" "-l" "racket/base" "-l" "ffi/unsafe" "-e" (format "~s" expression)) #:memory-limit limit-mb))
    (define code (worker-wait w))
    (begin0 (list code (port->string (worker-stdout w)) (worker-memory-limited? w)) (close-ports! w)))

  (test-case "a worker that reserves more than its limit and uses less goes on"
    (check-equal? (reserving 2000 '(begin (sleep 0.5) (display "done"))) '(0 "done" #f)))

  (test-case "a worker that uses what it reserved, past its limit, is ended, and that is told"
    (define ended (reserving 2000 `(begin (memset (cast at _intptr _pointer) 1 ,(* 900 1024 1024)) (sleep 30) (display "done"))))
    (check-not-equal? (car ended) 0)
    (check-equal? (cadr ended) "")
    (check-not-false (memq (caddr ended) (if (eq? (system-type) 'unix) '(#t unknown) '(#t))))))

;; The limit is the worker's for as long as it runs, also when the custodian that was current at its start is gone
(test-case "a worker keeps its memory limit after its custodian"
  (define c (make-custodian))
  (define w (parameterize ([current-custodian c])
              (launch-worker racket-exe (racket-args "(sleep 1) (define v (make-bytes (* 1024 1024 1024) 1)) (sleep 30)") #:memory-limit limit-mb)))
  (custodian-shutdown-all c)
  (define stopped (sync/timeout 20 (worker-subprocess w)))
  (check-not-false stopped "the worker was not stopped")
  (unless stopped (worker-kill! w)))

;; A worker that starts one of its own and says who that is; `more`, what it does then
(define (parent-args more)
  (racket-args (format "(define-values (p o i e) (subprocess #f #f #f ~s \"-n\" \"-l\" \"racket/base\" \"-e\" \"(sleep 60)\")) (writeln (subprocess-pid p)) (flush-output) ~a"
                       (path->string racket-exe) more)))
(define (gone? pid) (for/or ([_ (in-range 100)]) (or (not (process-alive? pid)) (begin (sleep 0.1) #f))))

;; On other systems a program asks for this with subprocess-group-enabled, which ends nothing but the worker on Windows (#626)
(test-case "with a worker ends what it started, however the worker is ended"
  (for* ([limit (in-list (list #f 1000))] [way (in-list '(kill custodian))])
    (define c (make-custodian))
    (define w (parameterize ([current-custodian c] [current-subprocess-custodian-mode 'kill] [subprocess-group-enabled #t])
                (launch-worker racket-exe (parent-args "(sleep 60)") #:memory-limit (and (eq? (system-type) 'windows) limit))))
    (define child (read (worker-stdout w)))
    (check-true (process-alive? child))
    (if (eq? way 'kill) (worker-kill! w) (custodian-shutdown-all c))
    (check-true (gone? child) (format "~a, limit ~a" way limit))
    (when (eq? way 'kill) (close-ports! w))))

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
