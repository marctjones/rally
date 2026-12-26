#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base rally/platform/files))
@(define ev (make-base-eval '(require rally/platform/files racket/file)))

@title[#:tag "files"]{Files}
@defmodule[rally/platform/files]

Moving files to the trash, showing them in the file manager, opening them, telling cloud
placeholders apart, and watching folders.

@tabular[#:sep @hspace[2] #:style 'boxed
  (list (list @bold{Service} @bold{macOS} @bold{Windows} @bold{Linux})
        (list @racket[trash!] "NSFileManager" "Recycle Bin" "freedesktop.org trash")
        (list @racket[reveal!] "Finder" "Explorer" "FileManager1 over D-Bus")
        (list "watching" "FSEvents" "ReadDirectoryChangesW" "inotify"))]

@section{Trash, Reveal, Open}

@defproc[(trash! [path path-string?]) void?]{
Moves @racket[path], a file, link or directory, to the trash, where the user can restore it from.
Raises @racket[exn:fail:filesystem] if @racket[path] does not exist or the system refuses.}

@defproc[(reveal! [path path-string?]) void?]{
Shows @racket[path] selected in the system's file manager. On Linux, when no file manager answers
@tt{org.freedesktop.FileManager1.ShowItems}, the folder holding it is opened instead.}

@defproc[(open-file [path path-string?]) void?]{Opens @racket[path] with the application the system
associates with it. Raises @racket[exn:fail:contract] for a file that @racket[runs-when-opened?], and
@racket[exn:fail] when the system has nothing that opens it. It may wait for the system's answer for some
seconds, so call it from a thread where a window must stay live.}

@defproc[(runs-when-opened? [path path-string?]) boolean?]{
Whether the system would run @racket[path] rather than show it: a program, a script with leave to run, or a file
that leads to one. The systems do that mostly without asking, so @racket[open-file] refuses such a file. A program
can ask here first and say why. It goes by the name's ending and, where the file has leave to run, by how it starts;
when it cannot tell, the answer is @racket[#t].

@examples[#:eval ev
(runs-when-opened? "letter.txt")
(runs-when-opened? (if (eq? (system-type 'os) 'windows) "setup.exe" "Setup.jar"))]}

@defproc[(open-url [url string?]) void?]{Opens @racket[url] with the system's handler for its scheme. A
@tt{file:} url is opened as @racket[open-file] opens the file it names. A string without a scheme is refused.}

@defproc[(cloud-only? [path path-string?]) boolean?]{
Returns @racket[#t] when @racket[path] is a placeholder whose contents live in the cloud (iCloud
Drive or a File Provider on macOS, OneDrive and other cloud files on Windows), so reading it would
download it. Always @racket[#f] on Linux.}

@section{Watching Folders}

@defstruct*[file-change ([kind change-kind/c] [path complete-path?] [entry entry-kind/c])
            #:transparent]{
One change below a watched folder. @racket[kind] is @racket['added], @racket['removed] or
@racket['modified], or @racket['rescan] when the system dropped events under @racket[path] (a queue
overflow, or the watched folder itself moved): list @racket[path] again. A rename is
@racket['removed] for the old path and @racket['added] for the new one. @racket[entry] says whether
@racket[path] is a @racket['file] or a @racket['directory], or @racket['unknown].}

@defthing[change-kind/c flat-contract?]{@racket[(or/c 'added 'removed 'modified 'rescan)]}
@defthing[entry-kind/c flat-contract?]{@racket[(or/c 'file 'directory 'unknown)]}

@defproc[(watch-folder [root path-string?]
                       [on-change (-> (listof file-change?) any)]
                       [#:debounce debounce (>=/c 0) 0.1]
                       [#:max-delay max-delay (>=/c 0) 1.0])
         folder-watch?]{
Watches @racket[root] and every folder below it, including folders made or moved in later. The
watch is armed when @racket[watch-folder] returns. Changes are collected until the tree has been
quiet for @racket[debounce] seconds, or at most @racket[max-delay] seconds after the first one, and
folded by @racket[fold-changes]; then @racket[on-change] is called with the batch, in a thread of
the watch's own. An exception from @racket[on-change] is logged and the watch goes on.

The watch owns a custodian holding its threads and system resources; @racket[stop-watch!] shuts it
down. None of the backends needs a file descriptor per folder.

@examples[#:eval ev
  (define-values (backend control) (make-test-files-backend))
  (define dir (make-temporary-directory))
  (define seen (make-channel))
  (parameterize ([current-files-backend backend])
    (define w (watch-folder dir (λ (changes) (channel-put seen changes)) #:debounce 0.01))
    (test-files-emit! control dir (list (file-change 'added (build-path dir "a.md") 'file)
                                        (file-change 'modified (build-path dir "a.md") 'file)))
    (begin0 (map file-change-kind (channel-get seen))
            (stop-watch! w)))]}

@defproc[(stop-watch! [w folder-watch?]) void?]{Stops @racket[w] and frees what it holds. Stopping
a stopped watch does nothing.}

@defproc[(folder-watch? [v any/c]) boolean?]{Recognizes the values @racket[watch-folder] returns.}
@defproc[(folder-watch-root [w folder-watch?]) complete-path?]{The folder @racket[w] watches.}
@defproc[(folder-watch-live? [w folder-watch?]) boolean?]{@racket[#t] until @racket[w] is stopped.}
@defproc[(live-watch-count) exact-nonnegative-integer?]{
The number of watches started and not yet stopped, in this process.}

@defproc[(fold-changes [changes (listof file-change?)]) (listof file-change?)]{
One change per path, @racket['rescan]s first, then in path order. A path's kinds fold in arrival
order: added then removed is nothing, removed then added is modified, added then modified stays
added, and anything then removed is removed.
@examples[#:eval ev
  (define a (build-path (find-system-path 'temp-dir) "a"))
  (define b (build-path (find-system-path 'temp-dir) "b"))
  (map file-change-kind
       (fold-changes (list (file-change 'added a 'file) (file-change 'removed a 'file)
                           (file-change 'removed b 'file) (file-change 'added b 'file))))]}

@section[#:tag "files-backends"]{Backends}

@defproc[(files-backend? [v any/c]) boolean?]{Recognizes a backend.}

@defproc[(make-files-backend [#:name name symbol?]
                             [#:trash! trash (-> complete-path? any)]
                             [#:reveal! reveal (-> complete-path? any)]
                             [#:open-file open-file (-> complete-path? any)]
                             [#:open-url open-url (-> string? any)]
                             [#:cloud-only? cloud-only (-> complete-path? any/c)]
                             [#:watch watch (-> complete-path? (-> (listof file-change?) any) (-> any))])
         files-backend?]{
A backend from its procedures. @racket[watch] arms a watch on a folder tree before it returns and
calls its second argument with raw changes, from threads of the current custodian; it returns a
procedure that stops the watch.}

@defproc[(files-backend-name [b files-backend?]) symbol?]{The backend's name, such as
@racket['macos], @racket['windows], @racket['unix] or @racket['test].}

@defparam[current-files-backend backend (or/c #f files-backend?)]{
The backend the services use; @racket[#f] means @racket[(system-files-backend)]. On the headless host
(@tt{RALLY_HOST=headless}), @racket[open-file], @racket[open-url], @racket[reveal!] and @racket[trash!] raise
when this is @racket[#f]. A test sets a stand-in, such as @racket[make-test-files-backend]. A test of a real
backend asks for it: @racket[(parameterize ([current-files-backend (system-files-backend)]) ...)].}

@defproc[(system-files-backend) files-backend?]{The backend for the running system, made once.}

@defproc[(make-test-files-backend) (values files-backend? test-files-control?)]{
A backend that touches nothing: it records each call, answers @racket[cloud-only?] as told, and
delivers the changes a test gives it.}

@defproc[(test-files-control? [v any/c]) boolean?]{Recognizes a test backend's control.}
@defproc[(test-files-calls [c test-files-control?]) (listof (cons/c symbol? (listof any/c)))]{
The calls made so far, oldest first, such as @racket[(list 'trash! path)]; a watch records
@racket['watch] and @racket['unwatch].}
@defproc[(test-files-emit! [c test-files-control?] [root path-string?] [changes (listof file-change?)]) void?]{
Delivers @racket[changes] as raw changes to the watch on @racket[root].}
@defproc[(test-files-watched [c test-files-control?]) (listof complete-path?)]{The folders watched now.}
@defproc[(set-test-files-cloud-only! [c test-files-control?] [answer (-> complete-path? boolean?)]) void?]{
How @racket[cloud-only?] answers from now on.}
