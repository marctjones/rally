#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base racket/os rally/platform/processes))
@(define ev (make-base-eval '(require rally/platform/processes racket/os)))

@title[#:tag "processes"]{Processes}
@defmodule[rally/platform/processes]

Whether a process is alive, how much memory it holds, and starting a worker under a memory limit.

@tabular[#:sep @hspace[2] #:style 'boxed
  (list (list @bold{Service} @bold{macOS} @bold{Windows} @bold{Linux})
        (list @racket[process-alive?] "kill(pid, 0)" "GetExitCodeProcess" "kill(pid, 0)")
        (list @racket[process-memory] "proc_pid_rusage" "K32GetProcessMemoryInfo" "/proc/pid/statm")
        (list "memory limit" "a watchdog on the footprint" "a Job Object" "a systemd scope, or RLIMIT_AS"))]

@section{Asking About a Process}

@defproc[(process-alive? [pid exact-nonnegative-integer?]) boolean?]{
Returns @racket[#t] if a process with id @racket[pid] exists, also one this program may not signal.
@examples[#:eval ev (process-alive? (getpid))]}

@defproc[(process-memory [pid exact-nonnegative-integer?]) (or/c #f exact-nonnegative-integer?)]{
The resident size of process @racket[pid] in bytes (its working set on Windows), or @racket[#f] if
there is no such process or the system does not say.
@examples[#:eval ev (> (process-memory (getpid)) 0)]}

@section{Workers Under a Memory Limit}

@defproc[(launch-worker [command path-string?] [args (listof string?)]
                        [#:memory-limit mb (or/c #f exact-positive-integer?) #f]
                        [#:stdout stdout (or/c #f (and/c output-port? file-stream-port?)) #f]
                        [#:stdin stdin (or/c #f (and/c input-port? file-stream-port?)) #f]
                        [#:stderr stderr (or/c #f (and/c output-port? file-stream-port?)) #f])
         worker?]{
Starts the program at @racket[command] (a path to the program; @envvar{PATH} is not searched) with
@racket[args], as @racket[subprocess] does with the given ports: where a port is @racket[#f], the
worker has a pipe instead. With @racket[mb], the system holds the worker to @racket[mb] megabytes:

@itemlist[
 @item{On Linux where systemd runs the session and may limit memory (control groups, version 2), the worker is in a scope
       of its own. The system ends it when it and the programs it starts hold more memory than the limit.}
 @item{On other Linux and Unix systems, @tt{/bin/sh} sets @tt{RLIMIT_AS} (address space) and execs
       the program in the same process, so the limit holds from its first instruction. An allocation
       past the limit fails in the worker.}
 @item{On Windows, the worker joins a Job Object that limits its committed memory and ends it if
       this program exits. An allocation past the limit fails in the worker.}
 @item{On macOS, which has no per-process memory limit a program may set on its child, a watchdog
       thread reads the worker's physical footprint every 50 ms and kills it once past the limit.}]}

@defproc[(worker? [v any/c]) boolean?]{Recognizes the values @racket[launch-worker] returns.}
@defproc[(worker-subprocess [w worker?]) subprocess?]{The worker's @racket[subprocess], a
synchronizable event that is ready when it exits.}
@defproc[(worker-stdout [w worker?]) (or/c #f input-port?)]{The pipe from the worker's standard
output, or @racket[#f] if a port was given.}
@defproc[(worker-stdin [w worker?]) (or/c #f output-port?)]{The pipe to its standard input.}
@defproc[(worker-stderr [w worker?]) (or/c #f input-port?)]{The pipe from its standard error.}
@defproc[(worker-memory-limit [w worker?]) (or/c #f exact-positive-integer?)]{The limit in megabytes.}
@defproc[(worker-pid [w worker?]) exact-nonnegative-integer?]{The worker's process id.}
@defproc[(worker-wait [w worker?]) exact-integer?]{Waits for the worker to exit; returns its exit code.}
@defproc[(worker-kill! [w worker?]) void?]{Ends the worker at once.}

@defproc[(worker-memory-limited? [w worker?]) (or/c #t #f 'unknown)]{
Whether the system stopped @racket[w] for exceeding its limit: @racket[#f] while it runs, when it
had no limit, or when it exited with code 0. On Windows the job reports the limit being hit and on
macOS the watchdog knows. On Linux systemd reports it, from version 253 on; without that, a limited worker that failed answers
@racket['unknown].}

@section[#:tag "processes-backends"]{Backends}

@defproc[(processes-backend? [v any/c]) boolean?]{Recognizes a backend.}

@defproc[(make-processes-backend
          [#:name name symbol?]
          [#:alive? alive? (-> exact-nonnegative-integer? any/c)]
          [#:memory memory (-> exact-nonnegative-integer? (or/c #f exact-nonnegative-integer?))]
          [#:launch launch (-> path? (listof string?) (or/c #f exact-positive-integer?)
                               (or/c #f file-stream-port?) (or/c #f file-stream-port?) (or/c #f file-stream-port?)
                               (values subprocess? (or/c #f input-port?) (or/c #f output-port?) (or/c #f input-port?)
                                       (-> (or/c #t #f 'unknown))))])
         processes-backend?]{
A backend from its procedures. @racket[launch] gets the limit in bytes and the three ports, and
returns @racket[subprocess]'s four results and a procedure that, after the worker exits, tells
whether the system stopped it for memory.}

@defproc[(processes-backend-name [b processes-backend?]) symbol?]{The backend's name, such as
@racket['macos], @racket['windows], @racket['unix] or @racket['test].}

@defparam[current-processes-backend backend (or/c #f processes-backend?)]{
The backend the services use; @racket[#f] means @racket[(system-processes-backend)].}

@defproc[(system-processes-backend) processes-backend?]{The backend for the running system, made once.}

@defproc[(make-test-processes-backend) (values processes-backend? test-processes-control?)]{
A backend that answers @racket[process-alive?] and @racket[process-memory] as told (by default: no
process exists) and records each call. Its @racket[launch-worker] starts the program for real,
without a limit.
@examples[#:eval ev
  (define-values (backend control) (make-test-processes-backend))
  (parameterize ([current-processes-backend backend])
    (set-test-processes-memory! control (λ (pid) (* 64 1024 1024)))
    (list (process-alive? 7) (process-memory 7)))
  (test-processes-calls control)]}

@defproc[(test-processes-control? [v any/c]) boolean?]{Recognizes a test backend's control.}
@defproc[(test-processes-calls [c test-processes-control?]) (listof (cons/c symbol? (listof any/c)))]{
The calls so far, oldest first: @racket[(list 'alive? pid)], @racket[(list 'memory pid)] and
@racket[(list 'launch command args limit-in-bytes)].}
@defproc[(set-test-processes-alive! [c test-processes-control?] [answer (-> exact-nonnegative-integer? boolean?)]) void?]{
How @racket[process-alive?] answers from now on.}
@defproc[(set-test-processes-memory! [c test-processes-control?]
                                     [answer (-> exact-nonnegative-integer? (or/c #f exact-nonnegative-integer?))]) void?]{
How @racket[process-memory] answers from now on.}
