#lang racket/base
;; The processes backend for Windows.
;; - alive?: OpenProcess, then GetExitCodeProcess is STILL_ACTIVE.
;; - memory: the working set, from K32GetProcessMemoryInfo.
;; - launch under a limit: a Job Object with JOB_OBJECT_LIMIT_PROCESS_MEMORY (committed memory) and
;;   KILL_ON_JOB_CLOSE (the worker never outlives this process). An allocation past the limit fails
;;   in the worker, and the job's completion port posts JOB_OBJECT_MSG_PROCESS_MEMORY_LIMIT, which
;;   is how worker-memory-limited? knows. Racket's `subprocess` cannot start a process suspended, so
;;   the process runs for a moment before it joins the job (tech-debt, filed against rally #47).
;; - launch in the sandbox: rally_sandbox starts the worker in an AppContainer and a job of its own, waits for it and gives on its exit code.
(require (rename-in racket/contract/base [-> c->]) ffi/unsafe file/sha1 racket/random "../processes.rkt" "sandbox.rkt")
(provide (contract-out [windows-processes-backend (c-> processes-backend?)]))

(define windows? (eq? (system-type) 'windows))
(define kernel32 (and windows? (ffi-lib "kernel32.dll")))
(define-syntax-rule (define-win name type)
  (define name (and kernel32 (get-ffi-obj (symbol->string 'name) kernel32 type (lambda () #f)))))
(define _HANDLE _intptr)
(define INVALID_HANDLE_VALUE -1)

(define-win OpenProcess (_fun _uint32 _int _uint32 -> _HANDLE))
(define-win CloseHandle (_fun _HANDLE -> _int))
(define-win GetExitCodeProcess (_fun _HANDLE (code : (_ptr o _uint32)) -> (ok : _int)
                                     -> (and (not (zero? ok)) code)))
(define-win K32GetProcessMemoryInfo (_fun _HANDLE _pointer _uint32 -> _int))
(define-win GetLastError (_fun -> _uint32))
(define-win CreateJobObjectW (_fun _pointer _pointer -> _HANDLE))
(define-win SetInformationJobObject (_fun _HANDLE _int _pointer _uint32 -> _int))
(define-win AssignProcessToJobObject (_fun _HANDLE _HANDLE -> _int))
(define-win CreateIoCompletionPort (_fun _HANDLE _HANDLE _uintptr _uint32 -> _HANDLE))
(define-win GetQueuedCompletionStatus
  (_fun _HANDLE (msg : (_ptr o _uint32)) (key : (_ptr o _uintptr)) (ov : (_ptr o _pointer)) _uint32
        -> (ok : _int) -> (and (not (zero? ok)) msg)))

(define PROCESS_TERMINATE #x1)
(define PROCESS_SET_QUOTA #x100)
(define PROCESS_QUERY_LIMITED_INFORMATION #x1000)
(define STILL_ACTIVE 259)

(define (call-with-process pid access proc)
  (define h (if (positive? pid) (OpenProcess access 0 pid) 0))
  (if (zero? h)
      #f
      (dynamic-wind void (lambda () (proc h)) (lambda () (CloseHandle h)))))

(define (running? h) (eqv? (GetExitCodeProcess h) STILL_ACTIVE))

(define (alive? pid)
  (call-with-process pid PROCESS_QUERY_LIMITED_INFORMATION running?))

;; PROCESS_MEMORY_COUNTERS on 64-bit Windows: cb, PageFaultCount, then SIZE_Ts from PeakWorkingSetSize
(define counters-size 72)
(define working-set-offset 16)

(define (memory pid)
  (call-with-process pid PROCESS_QUERY_LIMITED_INFORMATION
    (lambda (h)
      (and (running? h)
           (let ([buf (malloc counters-size 'atomic-interior)])
             (ptr-set! buf _uint32 counters-size)
             (and (not (zero? (K32GetProcessMemoryInfo h buf counters-size)))
                  (ptr-ref buf _uint64 'abs working-set-offset)))))))

;; JOBOBJECT_EXTENDED_LIMIT_INFORMATION on 64-bit Windows: LimitFlags at 16, ProcessMemoryLimit at 112
(define JobObjectAssociateCompletionPortInformation 7)
(define JobObjectExtendedLimitInformation 9)
(define extended-limit-size 144)
(define limit-flags-offset 16)
(define process-memory-limit-offset 112)
(define JOB_OBJECT_LIMIT_PROCESS_MEMORY #x100)
(define JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE #x2000)
(define JOB_OBJECT_MSG_PROCESS_MEMORY_LIMIT 9)

(define (fail who what)
  (raise (exn:fail (format "launch-worker: ~a failed (Windows error ~a)" what (GetLastError))
                   (current-continuation-marks))))

(define (make-limited-job limit)
  (define job (CreateJobObjectW #f #f))
  (when (zero? job) (fail 'launch-worker "CreateJobObjectW"))
  (define info (malloc extended-limit-size 'atomic-interior))
  (memset info 0 extended-limit-size)
  (ptr-set! info _uint32 'abs limit-flags-offset
            (bitwise-ior JOB_OBJECT_LIMIT_PROCESS_MEMORY JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE))
  (ptr-set! info _uint64 'abs process-memory-limit-offset limit)
  (when (zero? (SetInformationJobObject job JobObjectExtendedLimitInformation info extended-limit-size))
    (fail 'launch-worker "SetInformationJobObject (limits)"))
  (define port (CreateIoCompletionPort INVALID_HANDLE_VALUE 0 0 1))
  (when (zero? port) (fail 'launch-worker "CreateIoCompletionPort"))
  ;; JOBOBJECT_ASSOCIATE_COMPLETION_PORT: CompletionKey, CompletionPort
  (define assoc (malloc 16 'atomic-interior))
  (ptr-set! assoc _intptr 0 0)
  (ptr-set! assoc _intptr 1 port)
  (when (zero? (SetInformationJobObject job JobObjectAssociateCompletionPortInformation assoc 16))
    (fail 'launch-worker "SetInformationJobObject (completion port)"))
  (values job port))

;; The messages the job posted so far, without waiting.
(define (job-messages port)
  (let loop ([acc '()])
    (define msg (GetQueuedCompletionStatus port 0))
    (if msg (loop (cons msg acc)) (reverse acc))))

(define (launch exe args limit out in err)
  (cond
    [(not limit)
     (define-values (sp o i e) (apply subprocess out in err exe args))
     (values sp o i e (lambda () #f))]
    [else
     (define-values (job port) (make-limited-job limit))
     (define-values (sp o i e) (apply subprocess out in err exe args))
     (define assigned?
       (call-with-process (subprocess-pid sp)
                          (bitwise-ior PROCESS_SET_QUOTA PROCESS_TERMINATE PROCESS_QUERY_LIMITED_INFORMATION)
                          (lambda (h) (not (zero? (AssignProcessToJobObject job h))))))
     (unless assigned?
       (subprocess-kill sp #t)
       (CloseHandle port) (CloseHandle job)
       (fail 'launch-worker "AssignProcessToJobObject"))
     ;; after exit: read the job's messages, then close the job (which ends nothing by then)
     (define hit? #f)
     (define reaper
       (thread (lambda ()
                 (sync sp)
                 (set! hit? (and (memv JOB_OBJECT_MSG_PROCESS_MEMORY_LIMIT (job-messages port)) #t))
                 (CloseHandle port)
                 (CloseHandle job))))
     (values sp o i e (lambda () (thread-wait reaper) hit?))]))

;; What native/rally-sandbox/src/windows.rs answers when the worker met its memory limit
(define out-of-memory #x52614D4D)
(define (launch-sandboxed exe args read write environment limit out in err)
  ;; new for each start, so that no worker has what another was given
  (define container (string-append "rally.sandbox." (bytes->hex-string (crypto-random-bytes 16))))
  (define-values (helper words)
    (helper-command exe args read write environment
                    #:extra (append (list "--container" container) (if limit (list "--memory" (number->string limit)) '()))))
  (define all (environment-variables-copy (current-environment-variables)))
  (for ([name (in-list (environment-variables-names environment))])
    (environment-variables-set! all name (environment-variables-ref environment name)))
  (define-values (sp o i e) (parameterize ([current-environment-variables all]) (apply subprocess out in err helper words)))
  ;; however the worker ended, by worker-kill! too
  (thread (lambda () (sync sp) (helper-release! read write container)))
  (values sp o i e (lambda () (eqv? (subprocess-status sp) out-of-memory))))

(define (windows-processes-backend)
  (make-processes-backend #:name 'windows #:alive? (lambda (pid) (and (alive? pid) #t))
                          #:memory memory #:launch launch
                          #:sandbox-problem helper-problem #:launch-sandboxed launch-sandboxed))
