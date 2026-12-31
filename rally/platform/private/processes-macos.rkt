#lang racket/base
;; The processes backend for macOS.
;; - alive?: kill(pid, 0), as on other Unix systems.
;; - memory: ri_resident_size from proc_pid_rusage (libproc).
;; - launch under a limit: macOS has no per-process memory limit a program may set on its child.
;;   setrlimit's RLIMIT_AS and RLIMIT_DATA are accepted and not enforced, and the jetsam limits
;;   (memorystatus_control, posix_spawnattr_setjetsam_ext) are private API that need privileges. So
;;   a watchdog thread (watchdog.rkt) reads the worker's physical footprint (ri_phys_footprint, what Activity Monitor
;;   calls Memory) every `watchdog-interval` seconds and kills it with SIGKILL once past the limit.
;; - launch in the sandbox: the same, of sandbox-exec, which becomes the worker (sandbox.rkt).
(require ffi/unsafe (only-in "system-library.rkt" define-abi-fact)
         "../processes.rkt" "processes-unix.rkt" "sandbox.rkt" "watchdog.rkt")
(provide macos-processes-backend)

(define libproc (ffi-lib "/usr/lib/libproc.dylib" #:fail (lambda () #f)))
(define proc_pid_rusage
  (and libproc (get-ffi-obj "proc_pid_rusage" libproc (_fun _int _int _pointer -> _int) (lambda () #f))))
(define RUSAGE_INFO_V0 0)
(define-abi-fact usage-size 96 #:c "sizeof(struct rusage_info_v0)")
(define-abi-fact resident-offset 64 #:c "offsetof(struct rusage_info_v0, ri_resident_size)")
(define-abi-fact footprint-offset 72 #:c "offsetof(struct rusage_info_v0, ri_phys_footprint)")

(define (rusage pid offset)
  (define buf (malloc usage-size 'atomic-interior))
  (and proc_pid_rusage (positive? pid)
       (zero? (proc_pid_rusage pid RUSAGE_INFO_V0 buf))
       (ptr-ref buf _uint64 'abs offset)))

(define (launch exe args limit out in err)
  (define-values (sp o i e) (apply subprocess out in err exe args))
  (values sp o i e (if limit (watch-memory sp limit (lambda (pid) (rusage pid footprint-offset))) (lambda () #f))))

(define (launch-sandboxed exe args read write environment limit out in err)
  (define-values (sandbox words) (mac-command exe args read write))
  (parameterize ([current-environment-variables environment]) (launch sandbox words limit out in err)))

(define (macos-processes-backend)
  (make-processes-backend #:name 'macos
                          #:alive? posix-alive?
                          #:memory (lambda (pid) (and (posix-alive? pid) (rusage pid resident-offset)))
                          #:launch launch
                          #:sandbox-problem mac-problem #:launch-sandboxed launch-sandboxed))
