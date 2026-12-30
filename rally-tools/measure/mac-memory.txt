#lang racket/base
;; what Activity Monitor calls memory (ri_phys_footprint) and the most it has been, in MB, of this process, from proc_pid_rusage
(require ffi/unsafe)
(provide figures)
(define proc_pid_rusage (get-ffi-obj "proc_pid_rusage" (ffi-lib "/usr/lib/libproc") (_fun _int _int _pointer -> _int)))
(define getpid (get-ffi-obj "getpid" #f (_fun -> _int)))
(define (figures)
  (define buffer (malloc 512 'atomic-interior))
  (unless (zero? (proc_pid_rusage (getpid) 4 buffer)) (error 'figures "no answer"))
  (define (mb at) (/ (ptr-ref buffer _uint64 'abs at) 1e6))
  (list 'private (mb 72) 'rss (mb 64) 'peak (mb 240)))
