#lang racket/base
;; Processes (rally #47): is a process alive, how much memory does it hold, and start a worker
;; under a memory limit the OS enforces.
;;
;; One interface, a backend per OS (private/processes-unix.rkt, -macos.rkt, -windows.rkt) chosen once
;; on first use, and a test backend that records calls and answers as told. A backend is a
;; `processes-backend`: plain procedures. `current-processes-backend` picks the one in use.
;;
;; Memory limits, by OS:
;; - Linux with systemd: a scope, whose control group has the limit. The kernel stops the worker, and systemd tells why.
;; - Linux without it, and other Unix: RLIMIT_AS, set by /bin/sh's `ulimit -v` just before it execs the
;;   command, so the limit holds from the command's first instruction. An allocation past it fails
;;   in the worker; the OS does not say that this is why the worker stopped.
;; - Windows: a Job Object with JOB_OBJECT_LIMIT_PROCESS_MEMORY and KILL_ON_JOB_CLOSE; the job's
;;   completion port tells when the limit was hit.
;; - macOS enforces no per-process memory limit that a program may set on its child (RLIMIT_AS
;;   and RLIMIT_DATA are accepted and ignored; jetsam limits are private API): a watchdog thread
;;   reads the worker's physical footprint and kills it past the limit (tech-debt, see the backend).
(require racket/contract/base racket/lazy-require "private/os.rkt")

(define stdio/c (or/c #f (and/c port? file-stream-port?)))

(provide
 (contract-out
  [process-alive? (-> exact-nonnegative-integer? boolean?)]
  [process-memory (-> exact-nonnegative-integer? (or/c #f exact-nonnegative-integer?))]
  [launch-worker (->* (path-string? (listof string?))
                      (#:memory-limit (or/c #f exact-positive-integer?)
                       #:stdout (and/c stdio/c (or/c #f output-port?))
                       #:stdin (and/c stdio/c (or/c #f input-port?))
                       #:stderr (and/c stdio/c (or/c #f output-port?)))
                      worker?)]
  [worker? (-> any/c boolean?)]
  [worker-subprocess (-> worker? subprocess?)]
  [worker-stdout (-> worker? (or/c #f input-port?))]
  [worker-stdin (-> worker? (or/c #f output-port?))]
  [worker-stderr (-> worker? (or/c #f input-port?))]
  [worker-memory-limit (-> worker? (or/c #f exact-positive-integer?))]
  [worker-pid (-> worker? exact-nonnegative-integer?)]
  [worker-wait (-> worker? exact-integer?)]
  [worker-kill! (-> worker? void?)]
  [worker-memory-limited? (-> worker? (or/c #t #f 'unknown))]
  [processes-backend? (-> any/c boolean?)]
  [make-processes-backend
   (->* (#:name symbol?
         #:alive? (-> exact-nonnegative-integer? any/c)
         #:memory (-> exact-nonnegative-integer? (or/c #f exact-nonnegative-integer?))
         #:launch (-> path? (listof string?) (or/c #f exact-positive-integer?)
                      stdio/c stdio/c stdio/c
                      (values subprocess? (or/c #f input-port?) (or/c #f output-port?) (or/c #f input-port?)
                              (-> (or/c #t #f 'unknown)))))
        processes-backend?)]
  [processes-backend-name (-> processes-backend? symbol?)]
  [current-processes-backend (parameter/c (or/c #f processes-backend?))]
  [system-processes-backend (-> processes-backend?)]
  [make-test-processes-backend (-> (values processes-backend? test-processes-control?))]
  [test-processes-control? (-> any/c boolean?)]
  [test-processes-calls (-> test-processes-control? (listof (cons/c symbol? (listof any/c))))]
  [set-test-processes-alive! (-> test-processes-control? (-> exact-nonnegative-integer? boolean?) void?)]
  [set-test-processes-memory!
   (-> test-processes-control? (-> exact-nonnegative-integer? (or/c #f exact-nonnegative-integer?)) void?)]))

(lazy-require ["private/processes-unix.rkt" (unix-processes-backend)]
              ["private/processes-macos.rkt" (macos-processes-backend)]
              ["private/processes-windows.rkt" (windows-processes-backend)])

;; ---- backends -------------------------------------------------------------------------------

(struct processes-backend (name alive? memory launch))

(define (make-processes-backend #:name name #:alive? alive #:memory memory #:launch launch)
  (processes-backend name alive memory launch))

(define system-backend #f)
(define (system-processes-backend)
  ;; chosen once: the OS does not change under a running program
  (unless system-backend
    (set! system-backend
          (case (platform-os)
            [(macos) (macos-processes-backend)]
            [(windows) (windows-processes-backend)]
            [else (unix-processes-backend)])))
  system-backend)

;; #f means the system's backend, loaded on first use
(define current-processes-backend (make-parameter #f))
(define (backend) (or (current-processes-backend) (system-processes-backend)))

;; ---- the services ---------------------------------------------------------------------------

(define (process-alive? pid) (and ((processes-backend-alive? (backend)) pid) #t))
(define (process-memory pid) ((processes-backend-memory (backend)) pid))

;; memory-limited: after exit, whether the OS stopped it for memory (#t, #f or 'unknown)
(struct worker (subprocess stdout stdin stderr memory-limit memory-limited))

(define (launch-worker command args #:memory-limit [mb #f]
                       #:stdout [out #f] #:stdin [in #f] #:stderr [err #f])
  (define exe (if (string? command) (string->path command) command))
  (define-values (sp o i e limited)
    ((processes-backend-launch (backend)) exe args (and mb (* mb 1024 1024)) out in err))
  (worker sp o i e mb limited))

(define (worker-pid w) (subprocess-pid (worker-subprocess w)))
(define (worker-wait w)
  (subprocess-wait (worker-subprocess w))
  (subprocess-status (worker-subprocess w)))
(define (worker-kill! w) (subprocess-kill (worker-subprocess w) #t))

;; #f while the worker runs and when it ran without a limit
(define (worker-memory-limited? w)
  (cond
    [(eq? (subprocess-status (worker-subprocess w)) 'running) #f]
    [(not (worker-memory-limit w)) #f]
    [else ((worker-memory-limited w))]))

;; ---- the test backend -----------------------------------------------------------------------

(struct test-processes-control ([calls #:mutable] [alive #:mutable] [memory #:mutable]))

;; Answers alive? and memory as told; launch records the call and starts the program for real,
;; without a limit, so a test still gets a working subprocess.
(define (make-test-processes-backend)
  (define ctl (test-processes-control '() (lambda (pid) #f) (lambda (pid) #f)))
  (define (record! name . args)
    (set-test-processes-control-calls! ctl (cons (cons name args) (test-processes-control-calls ctl))))
  (values
   (make-processes-backend
    #:name 'test
    #:alive? (lambda (pid) (record! 'alive? pid) ((test-processes-control-alive ctl) pid))
    #:memory (lambda (pid) (record! 'memory pid) ((test-processes-control-memory ctl) pid))
    #:launch (lambda (exe args limit out in err)
               (record! 'launch exe args limit)
               (define-values (sp o i e) (apply subprocess out in err exe args))
               (values sp o i e (lambda () #f))))
   ctl))

(define (test-processes-calls ctl) (reverse (test-processes-control-calls ctl)))
(define (set-test-processes-alive! ctl f) (set-test-processes-control-alive! ctl f))
(define (set-test-processes-memory! ctl f) (set-test-processes-control-memory! ctl f))
