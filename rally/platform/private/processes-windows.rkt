#lang racket/base
;; The processes backend for Windows.
;; - alive?: OpenProcess, then GetExitCodeProcess is STILL_ACTIVE.
;; - memory: the working set, from K32GetProcessMemoryInfo.
;; - launch: every worker is in a Job Object of its own, with what it starts. Once the worker has ended, in whatever way, the
;;   rest of the job is ended too (rally #626): Windows has no groups that a signal goes to, and ends only the process it is told.
;;   Racket's `subprocess` cannot start a process suspended, so the process runs for a moment before it joins the job (rally #93).
;; - under a limit: the job has JOB_OBJECT_LIMIT_PROCESS_MEMORY (committed memory). An allocation past the limit fails in the worker,
;;   and the job's completion port posts JOB_OBJECT_MSG_PROCESS_MEMORY_LIMIT, which is how worker-memory-limited? knows.
;; - KILL_ON_JOB_CLOSE, with which nothing in the job outlives this process, is for a limited worker, and for one whose custodian
;;   is to end it (current-subprocess-custodian-mode). Any other goes on when this program exits, as a subprocess does.
;; - launch in the sandbox: rally_sandbox starts the worker in an AppContainer and a job of its own, waits for it and gives on its exit code.
(require "system-library.rkt" ffi/unsafe file/sha1 racket/random "../processes.rkt" "sandbox.rkt" "spawn.rkt")
(provide windows-processes-backend)

(define windows? (eq? (system-type) 'windows))
(define kernel32 (and windows? (system-library "kernel32.dll")))
(define-syntax-rule (define-win name type)
  (define name (and kernel32 (get-ffi-obj (symbol->string 'name) kernel32 type (lambda () #f)))))
(define _HANDLE _intptr)
(define INVALID_HANDLE_VALUE -1)

(define-win OpenProcess (_fun _uint32 _int _uint32 -> _HANDLE))
(define-win CloseHandle (_fun _HANDLE -> _int))
(define-win WaitForSingleObject (_fun _HANDLE _uint32 -> _uint32))
(define-win GetExitCodeProcess (_fun _HANDLE (code : (_ptr o _uint32)) -> (ok : _int)
                                     -> (and (not (zero? ok)) code)))
(define-win K32GetProcessMemoryInfo (_fun _HANDLE _pointer _uint32 -> _int))
(define-win GetLastError (_fun -> _uint32))
(define-win CreateJobObjectW (_fun _pointer _pointer -> _HANDLE))
(define-win SetInformationJobObject (_fun _HANDLE _int _pointer _uint32 -> _int))
(define-win AssignProcessToJobObject (_fun _HANDLE _HANDLE -> _int))
(define-win TerminateJobObject (_fun _HANDLE _uint32 -> _int))
(define-win CreateIoCompletionPort (_fun _HANDLE _HANDLE _uintptr _uint32 -> _HANDLE))
(define-win GetQueuedCompletionStatus
  (_fun _HANDLE (msg : (_ptr o _uint32)) (key : (_ptr o _uintptr)) (ov : (_ptr o _pointer)) _uint32
        -> (ok : _int) -> (and (not (zero? ok)) msg)))

(define PROCESS_TERMINATE #x1)
(define PROCESS_SET_QUOTA #x100)
(define PROCESS_QUERY_LIMITED_INFORMATION #x1000)
(define SYNCHRONIZE #x100000)
(define WAIT_TIMEOUT 258)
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
(define-abi-fact counters-size 72 #:c "sizeof(PROCESS_MEMORY_COUNTERS)")
(define-abi-fact working-set-offset 16 #:c "offsetof(PROCESS_MEMORY_COUNTERS, WorkingSetSize)")

(define (memory pid)
  (call-with-process pid PROCESS_QUERY_LIMITED_INFORMATION
    (lambda (h)
      (and (running? h)
           (let ([buf (malloc counters-size 'atomic-interior)])
             (ptr-set! buf _uint32 counters-size)
             (and (not (zero? (K32GetProcessMemoryInfo h buf counters-size)))
                  (ptr-ref buf _uint64 'abs working-set-offset)))))))

;; JOBOBJECT_EXTENDED_LIMIT_INFORMATION and JOBOBJECT_ASSOCIATE_COMPLETION_PORT on 64-bit Windows
(define JobObjectAssociateCompletionPortInformation 7)
(define JobObjectExtendedLimitInformation 9)
(define-abi-fact extended-limit-size 144 #:c "sizeof(JOBOBJECT_EXTENDED_LIMIT_INFORMATION)")
(define-abi-fact limit-flags-offset 16 #:c "offsetof(JOBOBJECT_EXTENDED_LIMIT_INFORMATION, BasicLimitInformation.LimitFlags)")
(define-abi-fact process-memory-limit-offset 112 #:c "offsetof(JOBOBJECT_EXTENDED_LIMIT_INFORMATION, ProcessMemoryLimit)")
(define-abi-fact association-size 16 #:c "sizeof(JOBOBJECT_ASSOCIATE_COMPLETION_PORT)")
(define-abi-fact completion-port-offset 8 #:c "offsetof(JOBOBJECT_ASSOCIATE_COMPLETION_PORT, CompletionPort)")
(define JOB_OBJECT_LIMIT_PROCESS_MEMORY #x100)
(define JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE #x2000)
(define JOB_OBJECT_MSG_PROCESS_MEMORY_LIMIT 9)

(define (fail who what)
  (raise (exn:fail (format "launch-worker: ~a failed (Windows error ~a)" what (GetLastError))
                   (current-continuation-marks))))

(define (make-job limit kill-on-close?)
  (define job (CreateJobObjectW #f #f))
  (when (zero? job) (fail 'launch-worker "CreateJobObjectW"))
  (define info (malloc extended-limit-size 'atomic-interior))
  (memset info 0 extended-limit-size)
  (ptr-set! info _uint32 'abs limit-flags-offset
            (bitwise-ior (if limit JOB_OBJECT_LIMIT_PROCESS_MEMORY 0) (if kill-on-close? JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE 0)))
  (when limit (ptr-set! info _uint64 'abs process-memory-limit-offset limit))
  (when (zero? (SetInformationJobObject job JobObjectExtendedLimitInformation info extended-limit-size))
    (fail 'launch-worker "SetInformationJobObject (limits)"))
  (define port (CreateIoCompletionPort INVALID_HANDLE_VALUE 0 0 1))
  (when (zero? port) (fail 'launch-worker "CreateIoCompletionPort"))
  (define assoc (malloc association-size 'atomic-interior))
  (memset assoc 0 association-size)      ; its key is not read
  (ptr-set! assoc _intptr 'abs completion-port-offset port)
  (when (zero? (SetInformationJobObject job JobObjectAssociateCompletionPortInformation assoc association-size))
    (fail 'launch-worker "SetInformationJobObject (completion port)"))
  (values job port))

;; The messages the job posted so far, without waiting.
(define (job-messages port)
  (let loop ([acc '()])
    (define msg (GetQueuedCompletionStatus port 0))
    (if msg (loop (cons msg acc)) (reverse acc))))

;; Waits, in this thread alone, until Windows is through with the process of h. Its exit code can be read before that, and then Racket
;; has it as done, while ending its job would still put the job's code in the place of its own (rally #633).
(define (wait-until-gone h)
  (let loop ([pause 0.001])
    (when (eqv? (WaitForSingleObject h 0) WAIT_TIMEOUT) (sleep pause) (loop (min 0.1 (* 2 pause))))))

(define (launch exe args limit out in err)
  (define-values (job port) (make-job limit (or limit (current-subprocess-custodian-mode))))
  (define (close-job!) (CloseHandle port) (CloseHandle job))
  (define-values (sp o i e)
    (with-handlers ([void (lambda (x) (close-job!) (raise x))]) (apply subprocess out in err exe args)))
  (define assigned?
    (call-with-process (subprocess-pid sp)
                       (bitwise-ior PROCESS_SET_QUOTA PROCESS_TERMINATE PROCESS_QUERY_LIMITED_INFORMATION)
                       (lambda (h) (not (zero? (AssignProcessToJobObject job h))))))
  ;; one that has ended by now joins no job, and needs none
  (unless (or assigned? (not (eq? (subprocess-status sp) 'running)))
    (define why (exn:fail (format "launch-worker: AssignProcessToJobObject failed (Windows error ~a)" (GetLastError)) (current-continuation-marks)))
    (subprocess-kill sp #t)
    (close-job!)
    (raise why))
  ;; 0 where it is gone already
  (define process (OpenProcess SYNCHRONIZE 0 (subprocess-pid sp)))
  ;; once the worker has ended: read the job's messages, then end what it started
  (define hit? #f)
  (define reaper
    (thread-apart (lambda ()
                    (sync sp)
                    (unless (zero? process) (wait-until-gone process) (CloseHandle process))
                    (set! hit? (and (memv JOB_OBJECT_MSG_PROCESS_MEMORY_LIMIT (job-messages port)) #t))
                    (TerminateJobObject job 1)
                    (close-job!))))
  (values sp o i e (lambda () (thread-wait reaper) hit?)))

;; What native/rally-sandbox/src/windows.rs answers when the worker met its memory limit
(define out-of-memory #x52614D4D)
(define (launch-sandboxed exe args read write environment limit out in err)
  ;; new for each start, so that no worker has what another was given
  (define container (string-append "rally.sandbox." (bytes->hex-string (crypto-random-bytes 16))))
  (define-values (helper words)
    (helper-command exe args read write environment
                    #:extra (append (list "--container" container) (if limit (list "--memory" (number->string limit)) '()))))
  (define-values (sp o i e) (parameterize ([current-environment-variables (helper-environment environment)]) (apply subprocess out in err helper words)))
  ;; however the worker ended, by worker-kill! too
  (thread-apart (lambda () (sync sp) (helper-release! read write container)))
  (values sp o i e (lambda () (eqv? (subprocess-status sp) out-of-memory))))

(define (windows-processes-backend)
  (make-processes-backend #:name 'windows #:alive? (lambda (pid) (and (alive? pid) #t))
                          #:memory memory #:launch launch
                          #:sandbox-problem helper-problem #:launch-sandboxed launch-sandboxed))
