#lang scribble/manual
@; Extensions in programs of their own (rally #503). Nothing here is evaluated: an extension is a process in the system's sandbox.
@(require "constructor-entry.rkt"
          (for-label racket/base racket/contract/base rally rally/element rally/objects rally/door rally/door-tools rally/owners (except-in rally/extensions door-caller-gone door-caller-name door-caller? door-operation door-operation-tool door-operation?) rally/extension-program rally/description))

@title[#:tag "extensions"]{Extensions that nobody vouches for}

A program can run code that a stranger wrote, and show what it shows, without trusting it. Each such @deftech{extension} is a program of its own that the
system holds from its first instruction, as @racket[launch-sandboxed-worker] does: it opens no file but its own and those of Racket, has no network and starts no other program (one that tries the network gets an error, and with Linux may end soon after). It
sends views as data (@racketmodname[rally/describe]), and the application draws them. All else it has to ask for, and it gets what the application offers and the person allowed.

For code that you trust and that is only to keep to its place, an owner (@racketmodname[rally/owners]) is lighter: it runs in the program itself.

@section{An application and an extension}

The extension is a module. It loads nothing that draws:

@racketblock[
(code:comment "greeter.rkt")
(require rally/extension-program rally/describe)
(define (show! s)
  (show-view! (column/data (text/data s)
                           (button/data "Title" #:action 'title))))
(run-extension
 #:start (lambda ()
           (set-commands! (list (extension-command 'greet "Greet" #:for 'client)))
           (show! "Hello"))
 #:on-event (lambda (view e)
              (show! (hash-ref (ask-application "title") 'title)))
 #:on-command (lambda (id name) (show! (format "Hello ~a" name))))]

The application starts it, places its view, and gives its commands to the elements whose menus are to have them:

@racketblock[
(define title
  (door-operation (door-tool "title" 'read #:description "The title of what is open")
                  (lambda (input caller) (hasheq 'title "Lease"))))
(define greeter
  (start-extension "greeter.rkt" #:name "Greeter"
                   #:operations (list title)
                   #:kinds (list (shared-kind 'client client? client-name))))
(open-window
 (column (column #:commands (extension-commands greeter)
                 (text "Ada" #:presents ada))
         (extension-view greeter)))]

@racketidfont{rally-kit/extension-control} has what the person needs: a switch that asks first and says what the extension may do, and a frame round its view that says whose it is.

@section{What an extension can and cannot do}

@itemlist[
 @item{@bold{It sees} what the person types and does in its own views, the data of a thing when the person chooses one of its commands for that thing, and what an operation gives it. It can't read the windows, list
       the things in them, or have a person point at one.}
 @item{@bold{It reaches} files, the clipboard, notifications and the network only through an operation that you write. What an operation gives away is yours to judge: Rally can't know what is in it.}
 @item{@bold{It reads its own folder}, and everything below. So give each extension a folder of its own: one that lies as a single file among downloads can read them all, and extensions beside each other read each other.}
 @item{@bold{It can't pass for the application.} A view that names files to drag, or claims to present one of the application's things, is refused. Say beside the view whose it is, as the kit's frame does. A value
       that it drags is taken by its own drops alone, whatever tag it chose.
       What it drags is still only data: a drop of yours that takes a value has to test for more than plain data.}
 @item{@bold{It can't hold up a window.} Nothing waits for it. Its view has at most 1,000 parts, and 50,000 letters outside of lists, grids and editors; more is passed over, with a line in the log. The next view is taken once the last was
       drawn, and only while the interface is free for three quarters of the time. It can keep another core of the computer busy by itself.}
 @item{@bold{It can't pester.} A question to the person (an operation of the kind @racket['ask]) has to follow something that the person did with the extension within the last minute: pressed a button in its view, chose from a menu, or ran a command.
       Without that it may ask once, and again after a minute, two minutes, four and so on. Else it is refused with the code @racket["too-soon"].}
 @item{@bold{Stopping it doesn't take back what it did.} A request that is running goes on to its end, unless its procedure heeds @racket[door-caller-gone].}
 @item{@bold{What it was told it can keep}, and show again. It can't send it anywhere, as long as no operation does that for it.}
 @item{@bold{The sandbox is the system's}, and what holds for @racket[launch-sandboxed-worker] holds here: names and sizes of files can be seen, and a fault in the system's sandbox is a way out.}]

@bold{What each one costs.} An extension is a Racket of its own. On Linux it takes about 130 MB of memory and half a second to a second to start. Its memory is limited, by @racket[#:memory-limit]. Its use of the processor
is not: one that computes without a pause keeps a core busy until it is stopped.

@subsection[#:tag "extension-modules"]{In a packaged application}

An application made by @exec{raco rally-bundle} starts extensions too, when its description says @tt{(extensions #t)}. There is no Racket on the person's computer to count on, so an extension finds only what the application brings
for it: @racketmodname[racket/base], @racketidfont{racket/list}, @racketidfont{racket/string}, @racketidfont{racket/math}, @racketidfont{racket/match}, @racketidfont{racket/format}, @racketidfont{racket/set},
@racketidfont{racket/date}, @racketidfont{json}, @racketmodname[rally/extension-program] and @racketidfont{rally/describe}. Anything else it has to bring as files of its own, beside its module. An extension may be source, or compiled by the
same version of Racket. Source takes longer to start.

The extension can read the compiled modules of these libraries, of Rally, and of the packages that the application uses. It can't read the application's own modules or any other file of it.

@section{The application's side}
@defmodule[rally/extensions]
@margin-note{Everything here may still change before the first stable release.}

@defproc[(start-extension [file path-string?] [#:name name extension-title?]
                          [#:operations operations (listof door-operation?) '()]
                          [#:may may (or/c 'read 'ask 'act) 'act]
                          [#:views views (non-empty-listof symbol?) '(main)]
                          [#:kinds kinds (listof shared-kind?) '()]
                          [#:read read (listof path-string?) '()]
                          [#:arguments arguments (listof string?) '()]
                          [#:memory-limit megabytes exact-positive-integer? 500]
                          [#:patience seconds (>/c 0) 10]) extension?]{
Starts the module in @racket[file], and its submodule @racketidfont{main} if it has one, in the system's sandbox. It may read the folder that the file is in, and @racket[read]. It raises an @racket[exn:fail] where
there is no sandbox: no extension is started without one. The call returns at once, and the extension ends with the custodian of the caller.

@racket[operations] are what it may ask for, written as for a door (@racket[door-operation]), so that the same request can serve both. @racket[may] is what the person allowed: only those that read, those that ask the
person too, or all. @racket[name] is what a person reads, also beside each of its commands.

@racket[seconds] is how long it may take over one event before its state is @racket['slow]. It ends by itself, with a reason, when it takes more memory than it may, sends what makes no sense, leaves a
thousand messages or 32 MB unread, or has not begun after 30 seconds. At most eight of its requests are open at a time, one of them a question to the person.}
@defproc[(extension? [v any/c]) boolean?]{Whether @racket[v] is one, running or ended.}
@defproc[(extension-name [e extension?]) string?]{Its name.}
@constructor-entry[(rally/private/windows/extension extension-view) ([e extension?]) signal-view?]{An element that shows the extension's view called @racket[view], one of the @racket[#:views] that it was started with.
@racket[kept-keys] are the keys that the application keeps for itself, as in @racket[description-view].

A view that is malformed or not allowed is noted in the log, and the last good one stays.}
@defproc[(extension-commands [e extension?]) signal?]{A signal of a list of @racket[command]s, for the @racket[#:commands] of the elements round the things. Each is on things of one shared kind, and its title says whose it is.}
@deftogether[(@defproc[(shared-kind [name symbol?] [of? (-> any/c any/c)] [to-data (-> any/c plain-data?)]) shared-kind?]
              @defproc[(shared-kind? [v any/c]) boolean?])]{Things that extensions may add commands for. @racket[of?] tells one, and @racket[to-data] makes what the extension gets when the person chooses a command
for it: give a number or a name, and no more than it needs.}
@deftogether[(@defproc[(extension-state [e extension?]) signal?]
              @defproc[(extension-ending [e extension?]) signal?])]{Signals. The state is @racket['starting], @racket['running], @racket['slow] or @racket['ended]. The ending is why it ended, in words for a
person, or @racket[#f] while it runs and when it was stopped.}
@defproc[(extension-stop! [e extension?] [#:gently? gently? any/c #f]) void?]{Ends it now. With @racket[gently?] it is told first and has half a second to end by itself.}
@defproc[(extension-title? [v any/c]) boolean?]{Whether @racket[v] can be the name of an extension, or the title of a command of its: a string of one line and at most 60 letters, without parentheses, spaces beside each other, and
letters that show as nothing or turn the order of others round. A person reads both to know whose something is. Test a name with this when it comes from the extension's own files.}
@defproc[(extension-problem) (or/c #f string?)]{Why no extension can be started here, or @racket[#f].}
@defproc[(extension-digest [folder path-string?]) string?]{A hash of the names and contents of all files in @racket[folder]. Keep what a person allowed by this and not by a name, so that an extension that was changed is asked about again.
The files are read again when the extension starts: whoever can write in the folder between the two has the old permission. The extension itself can't.}

@section{The extension's side}
@defmodule[rally/extension-program]
@margin-note{Everything here may still change before the first stable release.}

This module takes the program's input and output for itself. While @racket[run-extension] runs, what the extension prints goes to the application's log, the first twenty pieces of it.

@defproc[(run-extension [#:start start (-> any) void]
                        [#:on-event on-event (-> symbol? view-event? any) void]
                        [#:on-command on-command (-> symbol? any/c any) void]) void?]{
Tells the application that the extension is there and hears it until it is to end. The procedures are called one after the other, on the thread that called this. One that raises is noted in the log, and the next
event is heard. @racket[on-event] gets the name of the view and what happened there; @racket[on-command] the command's id and the thing's data.}
@defproc[(show-view! [view description?] [name symbol? 'main]) void?]{What the view of that name shows from now on.}
@deftogether[(@defproc[(set-commands! [commands (listof extension-command?)]) void?]
              @defproc[(extension-command [id symbol?] [title string?] [#:for kind symbol?] [#:icon icon (or/c #f icon-name?) #f]) extension-command?]
              @defproc[(extension-command? [v any/c]) boolean?])]{The commands that the extension adds to things of the application's, at most fifty, in place of those before. @racket[kind] is the name of a
@racket[shared-kind].}
@defproc[(ask-application [name string?] [input (and/c hash? immutable?) (hasheq)]) any/c]{Asks for one of the application's operations and waits for what it gives. The input is a hash for JSON, as the operation declares it.}
@defstruct*[(exn:fail:refused exn:fail) ([code string?])]{Raised by @racket[ask-application] when there is no answer. The code is that of a door: @racket["not-allowed"], @racket["unknown-op"], @racket["bad-request"], @racket["busy"], @racket["too-soon"] or @racket["failed"].}
@deftogether[(@defproc[(extension-requests) (listof string?)]
              @defproc[(extension-views) (listof symbol?)])]{The operations that it may use, and the views that the application has a place for. Known once @racket[run-extension] has begun.}
