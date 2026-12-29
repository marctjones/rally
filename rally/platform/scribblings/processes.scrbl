#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base racket/os setup/dirs compiler/find-exe rally/platform/processes))
@(define ev (make-base-eval '(require rally/platform/processes racket/os)))

@title[#:tag "processes"]{Processes}
@defmodule[rally/platform/processes]

Whether a process is alive, how much memory it holds, and starting a worker: under a memory limit, or in a sandbox, where the
system holds it to the files it is given.

@tabular[#:sep @hspace[2] #:style 'boxed
  (list (list @bold{Service} @bold{macOS} @bold{Windows} @bold{Linux})
        (list @racket[process-alive?] "kill(pid, 0)" "GetExitCodeProcess" "kill(pid, 0)")
        (list @racket[process-memory] "proc_pid_rusage" "K32GetProcessMemoryInfo" "/proc/pid/statm")
        (list "memory limit" "a watchdog on the footprint" "a Job Object" "a systemd scope, or a watchdog")
        (list "sandbox" "sandbox-exec" "an AppContainer in a Job Object" "Landlock and seccomp"))]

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
 @item{On other Linux systems, a watchdog thread reads every 50 ms how much memory the worker has in use and kills it once past
       the limit. What it reserves and does not touch does not count, as in a program with a garbage collector. The memory it
       may write to is limited too, touched or not, to four times as much and at least 2 GB more, for a burst between two looks: an
       allocation past that fails in the worker.}
 @item{On Unix systems without Linux's @filepath{/proc}, @tt{/bin/sh} sets @tt{RLIMIT_AS} (address space) and execs
       the program in the same process. What the worker reserves counts there. An allocation past the limit fails in the worker.}
 @item{On Windows, the worker's Job Object limits its committed memory and ends it if
       this program exits. An allocation past the limit fails in the worker.}
 @item{On macOS, which has no per-process memory limit a program may set on its child, a watchdog
       thread reads the worker's physical footprint every 50 ms and kills it once past the limit.}]

On Windows what the worker started ends with it, however it ended, and by itself too. On other systems that goes on,
unless @racket[subprocess-group-enabled] was @racket[#t] when the worker was launched: then @racket[worker-kill!], and a
custodian that ends the worker, end it as well.}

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
macOS and on Linux without systemd the watchdog knows. With systemd it reports it, from version 253 on. On Linux and other Unix systems
a limited worker that failed and was not seen to pass its limit may answer @racket['unknown].}

@section[#:tag "sandbox"]{Workers in a Sandbox}

A program that reads a stranger's file does it best in a process of its own that can do little else. When the file is made to take over
whatever reads it, and does, it has then taken over a process that sees one folder and no network.

@defproc[(launch-sandboxed-worker [command path-string?] [args (listof string?)]
                                  [#:read read (listof path-string?) '()]
                                  [#:write write (listof path-string?) '()]
                                  [#:environment environment (listof (cons/c string? string?)) '()]
                                  [#:memory-limit mb (or/c #f exact-positive-integer?) #f]
                                  [#:stdout stdout (or/c #f (and/c output-port? file-stream-port?)) #f]
                                  [#:stdin stdin (or/c #f (and/c input-port? file-stream-port?)) #f]
                                  [#:stderr stderr (or/c #f (and/c output-port? file-stream-port?)) #f])
         worker?]{
Starts the program as @racket[launch-worker] does, and the system holds it from before its first instruction:

@itemlist[
 @item{It opens the files and folders in @racket[read], with all that is in them, and those in @racket[write], which it may also change.
       Beside them it opens what every program needs to start, such as the system's own libraries, its fonts and its time zones.}
 @item{It has no network, this computer's own addresses included, and reaches no other program of the person's.}
 @item{It has one process and cannot start a second.}
 @item{Of this program's environment it gets the variables that say where the system is and which language the person has, and
       @racket[environment], pairs of a name and a value. A key that this program was given in a variable stays here.}]

What it has to do with is then its arguments, its three ports and the files. It starts in the topmost folder, so give it whole paths.
Every path is followed to what it leads to. One that does not
exist raises @racket[exn:fail:contract], as does a whole disk.

Where the system cannot do all of that, nothing is started, and @racket[exn:fail:unsupported] is raised: ask @racket[sandbox-problem] first.

A worker written in Racket has to read Racket's own files too:

@racketblock[
(require compiler/find-exe setup/dirs rally/platform/processes)
(define racket (find-exe))
(define-values (racket-folder _name _dir?) (split-path racket))
(define tool (path->complete-path "convert"))     (code:comment "the folder with main.rkt and its compiled files")
(define file (path->complete-path "in.pdf"))
(launch-sandboxed-worker racket
                         (list (path->string (build-path tool "main.rkt")) (path->string file))
                         #:read (filter values
                                        (list racket-folder (find-collects-dir) (find-config-dir)
                                              (find-lib-dir) (find-dll-dir) tool file))
                         #:memory-limit 1024)
]

Compile it before (@exec{raco make convert/main.rkt}), since it cannot write what it compiles. A packaged worker, made with @exec{raco exe} and @exec{raco distribute}, needs
only its own folder in @racket[read].}

@defproc[(sandbox-problem) (or/c #f string?)]{
@racket[#f] when @racket[launch-sandboxed-worker] can hold a worker here, else what is missing, in words for a person. The first call
tries it, with a program that asks for a file it was not given.}

@subsection[#:tag "sandbox-limits"]{What Is Held, and What Is Not}

@itemlist[
 @item{@bold{Linux} needs version 6.2 of the kernel, of early 2023, with Landlock turned on, as the common distributions have it. An older one is refused. The worker
       has no capabilities, even where this program runs as root. It may put another program in its own place, one that it was given to
       read, which is held as it was.}
 @item{@bold{Windows} makes an AppContainer for each start and takes it away as the worker ends. Meanwhile the access lists of the files in
       @racket[read] and @racket[write] name it, so this program must be allowed to change those lists, and giving a folder of very many files takes
       seconds. A folder in Program Files, such as an installed Racket, costs nothing: every program in a container may read there. A program that can only be loaded at one address does not start there. @exec{Racket.exe} and the programs of @exec{raco exe} are such, and Rally starts
       those in a way of its own, except one made with @DFlag{embed-dlls}.}
 @item{@bold{macOS} has @exec{sandbox-exec}, which Apple calls deprecated and has nothing in the place of. A program that is in a sandbox itself, as one from the App Store is, cannot start one.}
 @item{Linux and Windows need the program @exec{rally_sandbox}, which installing Rally brings.}]

On every system:

@itemlist[
 @item{A worker can find out that a file exists, and its size and date, without reading it. Give it no secret in a name.}
 @item{It can use the processor without end, and fill the disk that a folder in @racket[write] is on. @racket[#:memory-limit] limits its memory. End one that takes too
       long with @racket[worker-kill!], and wait for it with a limit, as in @racket[(sync/timeout 30 (worker-subprocess w))].}
 @item{What it prints and what it leaves in @racket[write] can be made to harm whoever reads it: check it as you would the stranger's file. It can leave no symbolic
       link on Linux and macOS. On Windows it may leave a junction, a folder that leads elsewhere.}
 @item{A fault in the system itself can let it out.}]

@section[#:tag "processes-backends"]{Backends}

@defproc[(processes-backend? [v any/c]) boolean?]{Recognizes a backend.}

@defproc[(make-processes-backend
          [#:name name symbol?]
          [#:alive? alive? (-> exact-nonnegative-integer? any/c)]
          [#:memory memory (-> exact-nonnegative-integer? (or/c #f exact-nonnegative-integer?))]
          [#:launch launch (-> path? (listof string?) (or/c #f exact-positive-integer?)
                               (or/c #f file-stream-port?) (or/c #f file-stream-port?) (or/c #f file-stream-port?)
                               (values subprocess? (or/c #f input-port?) (or/c #f output-port?) (or/c #f input-port?)
                                       (-> (or/c #t #f 'unknown))))]
          [#:sandbox-problem problem (-> (or/c #f string?)) (λ () "this processes backend has no sandbox")]
          [#:launch-sandboxed launch-sandboxed
                              (-> path? (listof string?) (listof path?) (listof path?) environment-variables?
                                  (or/c #f exact-positive-integer?)
                                  (or/c #f file-stream-port?) (or/c #f file-stream-port?) (or/c #f file-stream-port?)
                                  (values subprocess? (or/c #f input-port?) (or/c #f output-port?) (or/c #f input-port?)
                                          (-> (or/c #t #f 'unknown))))
                              (λ _ (error "no sandbox"))])
         processes-backend?]{
A backend from its procedures. @racket[launch] gets the limit in bytes and the three ports, and
returns @racket[subprocess]'s four results and a procedure that, after the worker exits, tells
whether the system stopped it for memory. @racket[launch-sandboxed] gets also what the worker may read, what it may write, and its whole environment.}

@defproc[(processes-backend-name [b processes-backend?]) symbol?]{The backend's name, such as
@racket['macos], @racket['windows], @racket['unix] or @racket['test].}

@defparam[current-processes-backend backend (or/c #f processes-backend?)]{
The backend the services use; @racket[#f] means @racket[(system-processes-backend)].}

@defproc[(system-processes-backend) processes-backend?]{The backend for the running system, made once.}

@defproc[(make-test-processes-backend) (values processes-backend? test-processes-control?)]{
A backend that answers @racket[process-alive?] and @racket[process-memory] as told (by default: no
process exists) and records each call. Its @racket[launch-worker] and @racket[launch-sandboxed-worker] start the program for real,
without a limit and without a sandbox.
@examples[#:eval ev
  (define-values (backend control) (make-test-processes-backend))
  (parameterize ([current-processes-backend backend])
    (set-test-processes-memory! control (λ (pid) (* 64 1024 1024)))
    (list (process-alive? 7) (process-memory 7)))
  (test-processes-calls control)]}

@defproc[(test-processes-control? [v any/c]) boolean?]{Recognizes a test backend's control.}
@defproc[(test-processes-calls [c test-processes-control?]) (listof (cons/c symbol? (listof any/c)))]{
The calls so far, oldest first: @racket[(list 'alive? pid)], @racket[(list 'memory pid)],
@racket[(list 'launch command args limit-in-bytes)] and
@racket[(list 'launch-sandboxed command args read write limit-in-bytes)].}
@defproc[(set-test-processes-alive! [c test-processes-control?] [answer (-> exact-nonnegative-integer? boolean?)]) void?]{
How @racket[process-alive?] answers from now on.}
@defproc[(set-test-processes-memory! [c test-processes-control?]
                                     [answer (-> exact-nonnegative-integer? (or/c #f exact-nonnegative-integer?))]) void?]{
How @racket[process-memory] answers from now on.}
