#lang racket/base
;; The processes backend for Linux and other Unix systems.
;; - alive?: kill(pid, 0); ESRCH means gone, EPERM means alive but not ours.
;; - memory: the resident pages of /proc/<pid>/statm times the page size (#f where there is no /proc).
;; - launch, under a limit, where systemd runs the person's session and hands out memory control (cgroup v2): systemd-run
;;   puts itself in a scope, a control group of its own, and execs the command in the same process. The kernel ends the
;;   command when it and what it starts hold more memory than the limit, and systemd tells of it afterwards.
;; - launch, under a limit, on other Linux systems: a watchdog (watchdog.rkt) reads from /proc/<pid>/status what the worker has in use,
;;   and ends it past the limit. What a program reserves and does not touch does not count: one with a garbage collector or a compiler
;;   of its own reserves far more than it uses (rally #660). For a burst between two looks, and for when this program is held up,
;;   RLIMIT_DATA is a second guard, several times as high; /bin/sh sets it with `ulimit -d` and execs the command in the same process,
;;   so that it holds from the command's first instruction.
;; - launch, under a limit, without such a /proc: RLIMIT_AS in the same way, with `ulimit -v`, which counts what is reserved too.
;;   An allocation past either of them fails in the worker; the OS does not report that as the reason, so a failed worker that the
;;   watchdog did not end answers 'unknown.
;; - launch in the sandbox: the same, of rally_sandbox, which becomes the worker in its turn (sandbox.rkt).
(require (rename-in racket/contract/base [-> c->]) racket/file racket/string racket/port ffi/unsafe
         "../processes.rkt" "sandbox.rkt" "spawn.rkt" "watchdog.rkt")
(provide unix-processes-backend
         (contract-out [posix-alive? (c-> exact-nonnegative-integer? boolean?)]))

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

;; What a process has in use, in bytes, swapped out or not: its own pages and those it shares with others, but not the files it reads as
;; memory, which the system can let go of. #f where the system does not say. RssAnon and RssShmem are there since Linux 4.5.
(define (status-memory pid)
  (define lines
    (with-handlers ([exn:fail:filesystem? (lambda (_) '())])
      (file->lines (build-path "/proc" (number->string pid) "status"))))
  (define (said name)
    (for/or ([line (in-list lines)])
      (define found (regexp-match #px"^([A-Za-z]+):\\s+([0-9]+) kB" line))
      (and found (equal? (cadr found) name) (* 1024 (string->number (caddr found))))))
  (define own (said "RssAnon"))
  (define held (if own (+ own (or (said "RssShmem") 0)) (said "VmRSS")))
  (and held (+ held (or (said "VmSwap") 0))))

(define (launch exe args limit out in err)
  (define way (cond [(not limit) 'none] [(scopes?) 'scope] [(status-memory (getpid)) 'watchdog] [else 'ulimit]))
  (define-values (command more limited)
    (case way
      [(none) (values exe args (lambda (code) #f))]
      [(scope) (in-scope exe args limit)]
      [(watchdog) (under-ulimit "-d" exe args (guard-above limit))]
      [(ulimit) (under-ulimit "-v" exe args limit)]))
  (define-values (sp o i e) (apply subprocess out in err command more))
  (define ended-by-watchdog? (if (eq? way 'watchdog) (watch-memory sp limit status-memory) (lambda () #f)))
  (define asked #f)      ; what was said once the worker had ended: a box of it
  (values sp o i e
          (lambda ()
            (unless asked (set! asked (box (let ([code (subprocess-status sp)]) (or (ended-by-watchdog?) (and (not (eqv? code 0)) (limited code)))))))
            (unbox asked))))

;; Each of the two: a command and its arguments that become the worker, and a procedure from its exit code, when that is not
;; 0, to whether the limit ended it.

(define limit-script "ulimit \"$1\" \"$2\" && shift 2 && exec \"$@\"")
(define (under-ulimit which exe args limit)
  (values "/bin/sh" (list* "-c" limit-script "sh" which (number->string (quotient limit 1024)) (path->string exe) args) (lambda (code) 'unknown)))

;; Memory that may be written counts for RLIMIT_DATA, touched or not, so it is far above what may be in use.
(define gigabyte (* 1024 1024 1024))
(define (guard-above limit) (max (* 4 limit) (+ limit (* 2 gigabyte))))

(define getuid (get-ffi-obj "getuid" #f (_fun -> _uint32) (lambda () (lambda () 0))))
(define (systemd-run) (find-program "systemd-run" '("/usr/bin/systemd-run")))
(define (systemctl) (find-program "systemctl" '("/usr/bin/systemctl")))
;; Whether this person has a systemd of their own that may limit memory.
(define (scopes?)
  (define uid (getuid))
  (define runtime (getenv "XDG_RUNTIME_DIR"))
  (define controllers (format "/sys/fs/cgroup/user.slice/user-~a.slice/user@~a.service/cgroup.controllers" uid uid))
  (and runtime (file-exists? (build-path runtime "systemd" "private")) (systemd-run) (systemctl)
       (with-handlers ([exn:fail:filesystem? (lambda (_) #f)]) (member "memory" (string-split (file->string controllers))))
       #t))

(define getpid (get-ffi-obj "getpid" #f (_fun -> _int) (lambda () (lambda () 0))))
(define scopes-made 0)
(define (in-scope exe args limit)
  (set! scopes-made (add1 scopes-made))
  (define unit (format "rally-worker-~a-~a-~a.scope" (current-milliseconds) (getpid) scopes-made))
  (values (systemd-run)
          (list* "--user" "--scope" "--quiet" (string-append "--unit=" unit) "-p" (format "MemoryMax=~a" limit) "-p" "MemorySwapMax=0"
                 "--" (path->string exe) args)
          (lambda (code) (scope-limited unit code))))

;; A scope that ended well is forgotten at once; one that ran out of memory stays, failed, until it is reset. systemd hears of
;; the end a little after we do. Before systemd 253 a scope did not keep why it failed.
(define killed-code 137)
(define (scope-limited unit code)
  (define (state) (define-values (sp out in err) (subprocess #f #f #f (systemctl) "--user" "show" "-p" "ActiveState" "-p" "Result" unit))
    (close-output-port in)
    (begin0 (port->lines out) (close-input-port out) (close-input-port err) (subprocess-wait sp)))
  (let loop ([left 20])
    (define said (state))
    (cond
      [(member "Result=oom-kill" said)
       (start-program (systemctl) (list "--user" "reset-failed" unit))
       #t]
      [(and (positive? left) (not (member "ActiveState=inactive" said)) (not (member "ActiveState=failed" said))) (sleep 0.1) (loop (sub1 left))]
      [(eqv? code killed-code) 'unknown]
      [else #f])))

(define (launch-sandboxed exe args read write environment limit out in err)
  ;; systemd-run finds systemd by variables that the worker does not get
  (define-values (helper words) (helper-command exe args read write environment))
  (parameterize ([current-environment-variables (helper-environment environment)]) (launch helper words limit out in err)))

(define (unix-processes-backend)
  (make-processes-backend #:name 'unix #:alive? posix-alive? #:memory statm-memory #:launch launch
                          #:sandbox-problem helper-problem #:launch-sandboxed launch-sandboxed))
