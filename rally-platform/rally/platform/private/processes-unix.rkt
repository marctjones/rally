#lang racket/base
;; The processes backend for Linux and other Unix systems.
;; - alive?: kill(pid, 0); ESRCH means gone, EPERM means alive but not ours.
;; - memory: the resident pages of /proc/<pid>/statm times the page size (#f where there is no /proc).
;; - launch: under a limit, /bin/sh sets RLIMIT_AS with `ulimit -v` and execs the command in the same
;;   process, so the limit holds from the command's first instruction (no window in which a limit set
;;   after start, as prlimit would, has not yet applied). An allocation past it fails in the worker;
;;   the OS does not report that as the reason, so a failed limited worker answers 'unknown.
(require (rename-in racket/contract/base [-> c->]) racket/file racket/string ffi/unsafe
         "../processes.rkt")
(provide (contract-out [unix-processes-backend (c-> processes-backend?)]
                       [posix-alive? (c-> exact-nonnegative-integer? boolean?)]))

(define ESRCH 3)
(define kill (get-ffi-obj "kill" #f (_fun #:save-errno 'posix _int _int -> _int) (lambda () #f)))
(define getpagesize (get-ffi-obj "getpagesize" #f (_fun -> _int) (lambda () (lambda () 4096))))

(define (posix-alive? pid)
  (and (positive? pid)
       (or (zero? (kill pid 0))
           (not (= (saved-errno) ESRCH)))))

(define (statm-memory pid)
  (define f (build-path "/proc" (number->string pid) "statm"))
  (with-handlers ([exn:fail:filesystem? (lambda (e) #f)])
    (define fields (string-split (file->string f)))
    (* (string->number (cadr fields)) (getpagesize))))

(define limit-script "ulimit -v \"$1\" && shift && exec \"$@\"")

(define (launch exe args limit out in err)
  (define-values (sp o i e)
    (if limit
        (apply subprocess out in err "/bin/sh" "-c" limit-script "sh"
               (number->string (quotient limit 1024)) (path->string exe) args)
        (apply subprocess out in err exe args)))
  (values sp o i e
          (lambda () (if (eqv? (subprocess-status sp) 0) #f 'unknown))))

(define (unix-processes-backend)
  (make-processes-backend #:name 'unix #:alive? posix-alive? #:memory statm-memory #:launch launch))
