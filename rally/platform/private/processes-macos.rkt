#lang racket/base
;; The processes backend for macOS.
;; - alive?: kill(pid, 0), as on other Unix systems.
;; - memory: ri_resident_size from proc_pid_rusage (libproc).
;; - launch under a limit: macOS has no per-process memory limit a program may set on its child.
;;   setrlimit's RLIMIT_AS and RLIMIT_DATA are accepted and not enforced, and the jetsam limits
;;   (memorystatus_control, posix_spawnattr_setjetsam_ext) are private API that need privileges. So
;;   a watchdog thread reads the worker's physical footprint (ri_phys_footprint, what Activity Monitor
;;   calls Memory) every `watchdog-interval` seconds and kills it with SIGKILL once past the limit.
;;   It polls, and a burst between two reads can overshoot: tech-debt, filed against rally #47.
;; - launch in the sandbox: the same, of sandbox-exec, which becomes the worker (sandbox.rkt).
(require (rename-in racket/contract/base [-> c->]) ffi/unsafe
         "../processes.rkt" "processes-unix.rkt" "sandbox.rkt")
(provide (contract-out [macos-processes-backend (c-> processes-backend?)]
                       [watchdog-interval (parameter/c (and/c real? positive?))]))

(define watchdog-interval (make-parameter 0.05))

(define libproc (ffi-lib "/usr/lib/libproc.dylib" #:fail (lambda () #f)))
(define proc_pid_rusage
  (and libproc (get-ffi-obj "proc_pid_rusage" libproc (_fun _int _int _pointer -> _int) (lambda () #f))))
(define RUSAGE_INFO_V0 0)
(define resident-offset 64)       ; struct rusage_info_v0: ri_uuid[16], six uint64, ri_wired_size,
(define footprint-offset 72)      ; then ri_resident_size and ri_phys_footprint

(define (rusage pid offset)
  (define buf (malloc 128 'atomic-interior))
  (and proc_pid_rusage (positive? pid)
       (zero? (proc_pid_rusage pid RUSAGE_INFO_V0 buf))
       (ptr-ref buf _uint64 'abs offset)))

(define (launch exe args limit out in err)
  (define-values (sp o i e) (apply subprocess out in err exe args))
  (define killed? #f)
  (define watchdog
    (and limit
         (thread (lambda ()
                   (let loop ()
                     (unless (sync/timeout (watchdog-interval) sp)
                       (define used (rusage (subprocess-pid sp) footprint-offset))
                       (cond
                         [(and used (> used limit))
                          (set! killed? #t)
                          (subprocess-kill sp #t)]
                         [else (loop)])))))))
  (values sp o i e
          (lambda () (when watchdog (thread-wait watchdog)) killed?)))

(define (launch-sandboxed exe args read write environment limit out in err)
  (define-values (sandbox words) (mac-command exe args read write))
  (parameterize ([current-environment-variables environment]) (launch sandbox words limit out in err)))

(define (macos-processes-backend)
  (make-processes-backend #:name 'macos
                          #:alive? posix-alive?
                          #:memory (lambda (pid) (and (posix-alive? pid) (rusage pid resident-offset)))
                          #:launch launch
                          #:sandbox-problem mac-problem #:launch-sandboxed launch-sandboxed))
