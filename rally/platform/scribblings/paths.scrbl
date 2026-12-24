#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base rally/platform/paths))
@(define ev (make-base-eval '(require rally/platform/paths racket/file)))

@title[#:tag "paths"]{Paths}
@defmodule[rally/platform/paths]

Where a program keeps its configuration, data, cache and logs, by each system's convention.
Nothing is created until @racket[ensure-directory!] is called.

@tabular[#:sep @hspace[2] #:style 'boxed
  (list (list @bold{Folder} @bold{macOS} @bold{Windows} @bold{Linux})
        (list "config" "~/Library/Application Support/N" "RoamingAppData\\N" "$XDG_CONFIG_HOME/N")
        (list "data" "~/Library/Application Support/N" "RoamingAppData\\N" "$XDG_DATA_HOME/N")
        (list "cache" "~/Library/Caches/N" "LocalAppData\\N\\Cache" "$XDG_CACHE_HOME/N")
        (list "log" "~/Library/Logs/N" "LocalAppData\\N\\Logs" "$XDG_STATE_HOME/N/logs"))]

On Windows the folders come from @tt{SHGetKnownFolderPath}, not from environment variables. On
Linux an XDG variable that is unset, empty or relative is ignored and its default
(@tt{~/.config}, @tt{~/.local/share}, @tt{~/.cache}, @tt{~/.local/state}) used, as the XDG Base
Directory Specification requires.

@defstruct*[app-dirs ([config complete-path?] [data complete-path?] [cache complete-path?] [log complete-path?])
            #:transparent]{The four folders of one program.}

@defproc[(app-paths [name app-name?]) app-dirs?]{
The folders of the program called @racket[name].
@examples[#:eval ev
  (parameterize ([current-paths-backend (make-test-paths-backend "/home/me")])
    (app-paths "rackmac"))]}

@defproc[(app-name? [v any/c]) boolean?]{
A name that is one path element on every system: a non-empty string with none of
@litchar{/ \ : * ? " < > |} or NUL, not @racket["."] or @racket[".."], and not starting with a
space or ending with a space or a dot.
@examples[#:eval ev (app-name? "Rackmac") (app-name? "a/b")]}

@defproc[(ensure-directory! [dir path-string?]) complete-path?]{
Makes @racket[dir] and any missing parents, readable by the owner only where the system has
permission bits, and returns it as a complete path. A folder that exists is left alone.
@examples[#:eval ev
  (define root (make-temporary-directory))
  (parameterize ([current-paths-backend (make-test-paths-backend root)])
    (directory-exists? (ensure-directory! (app-dirs-log (app-paths "demo")))))]}

@section{Paths Backends}

@defproc[(paths-backend? [v any/c]) boolean?]{Recognizes a backend.}
@defproc[(make-paths-backend [#:name name symbol?] [#:app-paths app-paths (-> app-name? app-dirs?)])
         paths-backend?]{A backend from its procedure.}
@defproc[(paths-backend-name [b paths-backend?]) symbol?]{@racket['macos], @racket['windows],
@racket['unix] or @racket['test].}
@defparam[current-paths-backend backend (or/c #f paths-backend?)]{
The backend in use; @racket[#f] means @racket[(system-paths-backend)].}
@defproc[(system-paths-backend) paths-backend?]{The backend for the running system, made once.}
@defproc[(make-test-paths-backend [root path-string?]) paths-backend?]{
A backend that puts every folder under @racket[root], laid out as on Linux:
@filepath{config/N}, @filepath{data/N}, @filepath{cache/N} and @filepath{state/N/logs}.}
