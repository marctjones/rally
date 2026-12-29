#lang scribble/manual
@; The door for scripts and models (rally #366): the application's side, the client's, the format, and what a client
@; can and cannot do. Nothing here is evaluated: opening a door listens on the machine that makes the manual.
@(require (for-label racket/base racket/contract/base json rally rally/grid rally/dock rally/documents rally/print rally/forms rally/transfer rally/system rally/owners rally/editor rally/draw rally/element rally/test rally/door rally/door-client rally/door-mcp rally/dev))

@title[#:tag "door"]{A door for scripts and models}

A program can open a @deftech{door}: one documented way for another process, a script or a model, to read what its
windows mean and to do in them what a person could. A door serves the tree that assistive technology is given, the
one @racket[find] searches in a test, and runs the actions that tree offers. So a client sees and does what a person
with a screen reader can, and nothing else.

@margin-note{Everything here may still change before the first stable release.}

@section[#:tag "door-safety"]{What a client can do, and who can be one}

There is no door until the program opens one. Requiring @racketmodname[rally/door] listens to nothing, and no
environment variable or setting opens a door: the program calls @racket[open-door], or there is none.

@bold{Who can connect.} A program of the same person, on the same machine.

@itemlist[
 @item{The door listens on the loopback address, @litchar{127.0.0.1}, only. Nothing on another machine reaches it.
       At most 16 clients are in at once. A further one is told @litchar{refused} and closed, and runs no action. A connection is
       counted as a client once it has said the token; until then it is limited apart, in number, time and the length of its line.}
 @item{A connection's first line must carry the door's token: 256 random bits, made anew for each door. The token is
       in the door's file, which only the person who runs the program can read, from the moment the file exists. A
       connection that has not said the token within five seconds is closed.}
 @item{On macOS and Linux the file and its folder are closed to everyone else by their modes. On Windows the folder is
       in the person's profile, which the system keeps from other people; Rally sets nothing more there.}
 @item{The format is not HTTP, so a page in a web browser cannot speak it.}]

A program that runs as the same person can read the file, as it can read that person's other files. The door does
not defend against it, and nothing running as that person could. Another person on the same machine can reach the
port, and is closed out at the first line for want of the token. @racket[open-door] makes the folder it writes in
the owner's alone, so name a folder of the program's own with @racket[#:directory], never a shared one. A program
that is killed leaves its file behind: it names a port that another program may be given later, so a client should
expect to be refused there, and sends its token only to a door it means to trust.

@bold{A person can be asked first.} With @racket[#:ask] the program asks the person about each client that comes, by the name that
the client gives, and lets it in to act, to read, or not at all. The name proves nothing: any program of the same person can say any
name. So the question keeps out a client that the person did not expect, and does not tell a true one from one that pretends. The answer is for that client alone: another
that says the same name is asked about too.
@racketidfont{rally-kit/door-control} has the switch, the question and a sign that shows while the door is open, for an application that people use.

@bold{What a client with the token can do.}

@itemlist[
 @item{List the windows the program named, with their titles and sizes.}
 @item{Read each window's tree: every node's role, name, value, states, bounds and the names of its actions. That
       includes all text that is in view, and through a node's text, the whole text of a document that a text view shows.}
 @item{Run any action a node offers: press a button, choose a row, set a field's text, open a menu, give something the
       focus. It can do whatever a person could do in the window with these, and so whatever the program does in answer:
       save, delete, send.}]

@bold{What it never gets.}

@itemlist[
 @item{The contents of a password's field. For a node whose states have @racket['protected], which a
       @racket[text-field] with @racket[#:obscured?] has, the door sends no value, no text, no selection and no length:
       not even how many characters there are. A client may set such a field's text, as a person can type into it,
       and cannot read it back. An element of your own that holds a secret gives the state @racket['protected] in
       its semantics, and is kept the same way.}
 @item{What a node presents (@racket[#:presents]): the application's own value stays in the application.}
 @item{That a password's field was typed into. Events say that a window changed, and this change is left out, since a client could
       count the characters by it.}
 @item{The clipboard, the pixels of a window, files, or a window the program did not name.}
 @item{Anything from an element that is disabled: it offers no actions.}]

A client can press whatever a person can. If the program has a control that shows a password, a client can press
it, and the field is then an ordinary one whose text is read. A program that opens a door to such a window decides
that with open eyes, or opens the door with @racket[#:act? #f], with which a client reads and can do nothing.

@bold{What an application's window shows can be written by others}: a letter, a web page, a shared document. A model that reads it may take
a sentence there for an instruction. The tools below tell the model that what is shown is data, which helps and is no guarantee. So
let a model that you have not watched read only, keep what may never be done by it in @racket[door-read-only], and have the program ask the person
with the system's own alert before it does what cannot be undone: an alert is not in the tree, and a client cannot answer it.

@section[#:tag "module-rally-door"]{Opening a door: @racketidfont{rally/door}}
@defmodule[rally/door]
@margin-note{Everything here may still change before the first stable release.}

A program that lets scripts and models read its windows and act in them.

@racketblock[
(define window (open-window (column (button "Save" #:on-click save!)) #:title "Tasks"))
(define door (open-door (list window) #:name "Tasks"))]

@defproc[(open-door [windows (or/c (listof window?) (-> (listof window?)))]
                    [#:name name string? "rally"]
                    [#:act? act? boolean? #t]
                    [#:directory directory path-string? (door-directory)]
                    [#:ask ask (or/c #f
                                     (-> string? (-> (or/c 'act 'read 'refuse) any) any)
                                     (-> string? (-> (or/c 'act 'read 'refuse) any) signal? any)) #f])
         door?]{
Opens a door to @racket[windows]: a list, or a procedure that gives the list as it is now, for a program whose windows
come and go. The procedure runs on the interface thread. A closed window in the list is left out.

@racket[name] is what clients call the program; it need not be unique. With @racket[act?] as @racket[#f] a client can
read and run no action. The door's file is written in @racket[directory]: by default the folder of this person's
doors, @racket[(door-directory)].

@racket[ask] is called on the interface thread when a client comes, unless it was let in before and shows the pass it got then. It gets the client's
name for itself, cut short and made fit to show, and a procedure to call once with the answer, from any thread and at any time: the client waits. The answer
holds for that client until the door closes, and a refusal for its name too. After three refusals the door asks no more, and refuses whoever is new.
A client may go before the person has answered. An @racket[ask] that takes a third argument gets a @racket[signal] that is @racket[#f] until then, and @racket[#t] once the client has gone or the
door is closed: take the question away. That counts as no refusal, and the next client is asked about. With an @racket[ask] of two arguments the next client waits until the old question is
answered (rally #650). Without @racket[ask] any client with the token comes in.
With @racket[act?] as @racket[#f] the answer @racket['act] lets a client read, no more.

The door closes with @racket[door-close!], and when the custodian that was current here is shut down. Its file is
removed when the door is closed and when the program exits. A program that is killed leaves its file; a client
that tries it is told that the program is gone.

Each request runs on the interface thread, at one of its turns, as @racket[call-now] runs a procedure. An action
that waits for a person, such as one that shows the system's alert, answers the client only when it returns.}

@defproc[(door? [v any/c]) boolean?]{Whether @racket[v] is a door. A door prints with its name and port, and never
with its token.}
@defproc[(door-close! [door door?]) void?]{Closes the door and every connection to it, and removes its file. Closing
a closed door does nothing.}
@defproc[(door-clients [door door?]) signal?]{A signal of the names of the clients that are in now, each once, sorted: to show the person.}
@defproc[(door-read-only [el element?]) element?]{Gives @racket[el] back. From then on a client can read it and all that is in it, and is
offered no action there: for a control that only the person may use. So it is in a context menu opened over it.
An editing command is refused while it would act on such a part, whatever menu or button it is in.
@racketmodname[rally/element] gives it as well, for a part that is made for programs with a door and without.}
@defproc[(door-file [door door?]) path?]{The door's file, which holds its port and its token.}
@defproc[(door-port [door door?]) exact-positive-integer?]{The port it listens on, on @litchar{127.0.0.1}.}
@defthing[door-version exact-positive-integer?]{The number of the format this Rally speaks: @racket[1]. It goes up
when a client written for the old format would misread the new one.}

@section[#:tag "module-rally-door-client"]{A script's side: @racketidfont{rally/door-client}}
@defmodule[rally/door-client]
@margin-note{Everything here may still change before the first stable release.}

A script outside the program: it finds a door, reads the windows and acts in them. The module loads nothing of
Rally's windows or drawing, so a script starts as fast as Racket does.

@racketblock[
(define c (door-connect "Tasks"))
(define w (car (door-windows c)))
(door-act! c w (door-find c w #:role 'text-input #:name "New task") 'set-value "Buy milk")
(door-act! c w (door-find c w #:role 'button #:name "Add") 'press)
(door-disconnect! c)]

A window is given as its number or as the hash @racket[door-windows] gave; a node as its id or as its hash. What a
door sends is JSON, so a node's role, states and actions are strings: @racket["button"], not @racket['button]. A
value that is not there is @racket[(json-null)].

@defproc[(door-directory) path?]{The folder of the files of this person's doors, where @racket[open-door] writes
unless it is told another: @filepath{~/Library/Application Support/Rally/doors} on macOS, @filepath{Rally\doors} under
@envvar{LOCALAPPDATA} on Windows, and @filepath{rally/doors} under @envvar{XDG_RUNTIME_DIR} on Linux, or under
@envvar{XDG_STATE_HOME}, which is @filepath{~/.local/state} unless set, where there is no such folder.}
@defproc[(door-addresses [#:directory directory path-string? (door-directory)]) (listof door-address?)]{The doors
that this person's programs have open, read from the files in @racket[directory], in the order of the files' names.}
@defproc[(door-address? [v any/c]) boolean?]{Whether @racket[v] is a door's address. It prints without its token.}
@defproc[(door-address-name [address door-address?]) string?]{The name the program gave its door.}
@defproc[(door-address-pid [address door-address?]) exact-nonnegative-integer?]{The program's process id.}
@defproc[(door-address-port [address door-address?]) exact-positive-integer?]{The port the door listens on.}
@defproc[(door-address-file [address door-address?]) path?]{The file the address was read from.}

@defproc[(door-connect [to (or/c #f string? door-address?) #f]
                       [#:directory directory path-string? (door-directory)]
                       [#:as name (or/c #f string?) #f])
         door-connection?]{
Connects to a door and says its token: the door at an address, the one door whose program gave the name @racket[to],
or with @racket[#f] the only door there is. None, or more than one, raises @racket[exn:fail:door] with the code
@racket["no-door"], and so does a file whose program is gone. @racket[name] is what this client calls itself, for a program that asks
the person: then this waits for the answer, and a refusal raises with the code @racket["refused"]. All connections that
one process makes to a door under one name are one client, of which the person is asked once: the process keeps the pass that the door gave it, and tells nobody else.}
@defproc[(door-connection? [v any/c]) boolean?]{Whether @racket[v] is a connection to a door.}
@defproc[(door-disconnect! [connection door-connection?]) void?]{Closes the connection.}

@defproc[(door-windows [connection door-connection?]) (listof hash?)]{The program's windows, a hash for each:
@racket['window], its number, which stays the same while the window is open; @racket['title]; @racket['active],
whether it has the keyboard; @racket['width] and @racket['height].}

@defproc[(door-tree [connection door-connection?] [window (or/c exact-positive-integer? hash?)]) hash?]{The window's
root node as it is now. A node is a hash: @racket['id], which stays the same for as long as the node is there;
@racket['role]; @racket['control], what the program made it as, such as @racket["tabs"], or null for a row; @racket['name]; @racket['value], a string, a number or null; @racket['states] and @racket['actions],
lists of strings; @racket['bounds], a list of x, y, width and height in the window; @racket['extras], a hash of what
else is known, such as @racket['description] and @racket['shortcut]; and @racket['children], its nodes. Open menus
and dialogs are the last children of the root.}

@defproc[(door-find [connection door-connection?] [window (or/c exact-positive-integer? hash?)]
                    [#:role role (or/c #f symbol? string?) #f]
                    [#:name name (or/c #f string? regexp?) #f]
                    [#:value value (or/c #f string? real? regexp?) #f]
                    [#:states states (listof (or/c symbol? string?)) '()])
         any]{
The one node of the window that matches all that is given, as @racket[find] does in a test. None, or several, raises
@racket[exn:fail:door] with the code @racket["not-found"] and a message that says what there is. The tree is read
anew on each call.}
@defproc[(door-find-all [connection door-connection?] [window (or/c exact-positive-integer? hash?)]
                        [#:role role (or/c #f symbol? string?) #f]
                        [#:name name (or/c #f string? regexp?) #f]
                        [#:value value (or/c #f string? real? regexp?) #f]
                        [#:states states (listof (or/c symbol? string?)) '()])
         any]{Every node that matches, in the tree's order.}

@defproc[(door-text [connection door-connection?] [window (or/c exact-positive-integer? hash?)]
                    [node (or/c exact-positive-integer? hash?)])
         (or/c #f string?)]{
The node's text now: its own, else its value, else its children's, a line each, else its name. @racket[#f] for a
password's field; a password's field under the node adds nothing to its text.}

@defproc[(door-act! [connection door-connection?] [window (or/c exact-positive-integer? hash?)]
                    [node (or/c exact-positive-integer? hash?)] [action (or/c symbol? string?)]
                    [arg (or/c #f string? real? boolean? (cons/c exact-integer? exact-integer?)) #f])
         void?]{
Runs an action the node offers, one of its @racket['actions], as assistive technology would: @racket['press],
@racket['toggle], @racket['select], @racket['expand], @racket['focus], and for a field @racket['set-value] with the
new text, @racket['replace-selection] with a string, @racket['set-selection] with a pair of positions and, where Return does something,
@racket['submit]. It returns
when the action has run. An action the node does not have raises @racket[exn:fail:door] with the code
@racket["no-such-action"] and the names of those it has; a door opened with @racket[#:act? #f] answers
@racket["not-allowed"].}

@defproc[(door-watch! [connection door-connection?] [window (or/c exact-positive-integer? hash?)] [on? boolean? #t]) void?]{
Asks the door to tell when what it says of @racket[window] changes, and when the window closes; with @racket[#f], no longer. Nothing is
told to a client that has not asked.}
@defproc[(door-wait [connection door-connection?] [#:timeout seconds (or/c #f (>=/c 0)) #f]) (or/c #f hash?)]{
Waits for the next thing told: a hash with @racket['event], @racket["changed"] or @racket["closed"], and @racket['window], the window's number.
@racket[#f] when @racket[seconds] pass first. An event says that the tree is another, not what is different: read it again.
Changes that come faster than they are heard are told as one. That the text of a password's field changed is not told.

@racketblock[
(door-watch! c w)
(let loop ()
  (displayln (door-text c w (door-find c w #:role 'list #:name "Tasks")))
  (when (equal? (hash-ref (door-wait c) 'event) "changed") (loop)))]}

@defproc[(door-request [connection door-connection?] [op string?] [fields (and/c hash? immutable?) (hasheq)]) hash?]{
One request as the format has it, and its reply: for what no function here does, such as a part of a tree
(@racket["tree"] with a @racket['node]) or a text's selection (@racket["text"]).}

@defstruct*[(exn:fail:door exn:fail) ([code string?])]{What is raised when a door refuses or is not there.
@racket[code] is the door's own, listed with the format below, or one of the client's: @racket["no-door"],
@racket["not-found"], @racket["closed"].}

@section[#:tag "door-mcp"]{Tools for a model: @racketidfont{rally/door-mcp}}
@defmodule[rally/door-mcp]
@margin-note{Everything here may still change before the first stable release.}

A program that gives a door to a model as tools, in the @hyperlink["https://modelcontextprotocol.io"]{Model Context Protocol}, which Claude Code and other
assistants speak. The assistant starts it and talks to it over its standard input and output; it sends nothing anywhere else. What the model
reads goes to the model, and so to whoever runs it.

@subsection[#:tag "door-mcp-developing"]{While you write a program}

In the folder of the program, with Claude Code:

@verbatim|{claude mcp add --scope project rally -- racket -l- rally/door-mcp --app app.rkt}|

Or install the plugin that comes with Rally, which has the same tools and tells the model how to work with them. It asks for the file that starts your program, @filepath{main.rkt}
unless you say another:

@verbatim|{/plugin install rally --marketplace marctjones/rally}|

The tools start the program under @exec{rally/live} (@secref["live"]), so that each edit shows in it at once:

@itemlist[
 @item{@tt{start}, @tt{stop} and @tt{log}: run it, end it, and read what it printed. Its windows stay off your screen, unless you ask the model to show them;}
 @item{@tt{tree} and @tt{picture}: what a window holds, and what it looks like;}
 @item{@tt{inspect}: which lines of code made an element, and where each of its properties came from;}
 @item{@tt{act} and @tt{wait}: use it as a person would, and wait for what comes of it;}
 @item{@tt{windows} and @tt{text}: the windows, and the whole text of one node.}]

There is no tool that evaluates code in the running program. The program runs with your rights, as it does when you run it; so does code that the model
writes in its files, as soon as they are saved.

@subsection[#:tag "door-mcp-using"]{For a program that people use}

A program that opened a door, for instance with the switch of @racketidfont{rally-kit/door-control}, can be read and used with the tools @tt{windows}, @tt{tree}, @tt{text}, @tt{act} and @tt{wait}, as far
as the person at it allows:

@verbatim|{claude mcp add notes -- racket -l- rally/door-mcp Notes}|

Put @exec{--read-only} in front of the name for a program that lets others only read: the model then gets no tool @tt{act}. @tt{Notes} is the name that the program gave its door; without a name it is the only door there is. For people who have no Racket, @exec{racket rally-tools/door-mcp-program.rkt} makes a program of
it, @tt{rally-door-mcp}, for the system that it is run on: @tt{claude mcp add notes -- /path/to/rally-door-mcp Notes}.

An application that was installed as a Flatpak cannot be reached so: it keeps its files, the door's among them, where a program outside does not look,
and its network is its own.

@defproc[(serve-door [name (or/c #f string?) #f] [#:directory directory path-string? (door-directory)] [#:act? act? boolean? #t]
                     [#:in in input-port? (current-input-port)] [#:out out output-port? (current-output-port)]) void?]{Serves
the tools for the program whose door has @racket[name], or the only one there is, until @racket[in] ends. It connects at the first call of a tool, and again when the program was started anew. With
@racket[#f] for @racket[act?] there is no tool @tt{act} in the list, for a program whose door lets a client only read (@racket[open-door]'s @racket[#:act?]). It protects nothing: the door is what
refuses (rally #650).}
@defproc[(serve-program [file path-string?] [#:arguments arguments (listof string?) '()]
                        [#:in in input-port? (current-input-port)] [#:out out output-port? (current-output-port)]) void?]{Serves
the tools for the program in @racket[file] while it is being written. The program that they started ends with this.}

@section[#:tag "door-format"]{The format}

A client in any language needs only this. Find the door: its file is JSON with @litchar{"rally-door"} (the format's
number), @litchar{"name"}, @litchar{"pid"}, @litchar{"port"} and @litchar{"token"}. Connect to that port on
@litchar{127.0.0.1}. Then send requests and read replies: each is one JSON object on one line, in UTF-8, ended by a
newline. A reply follows its request, in order, and gives back the request's @litchar{"id"} when it had one. A line
may be 4 MiB at most.

@tabular[#:sep @hspace[2] #:style 'boxed
 (list (list @bold{Request} @bold{Reply})
       (list @litchar|{{"op":"hello","version":1,"token":T,"client":S,"pass":P}}|
             @litchar|{{"ok":true,"version":1,"application":NAME,"can":["read","act"],"operations":[S]}}|)
       (list @litchar|{{"op":"windows"}}|
             @litchar|{{"ok":true,"windows":[{"window":N,"title":S,"active":B,"width":W,"height":H}]}}|)
       (list @litchar|{{"op":"tree","window":N}}|
             @litchar|{{"ok":true,"version":1,"window":N,"focus":ID,"root":NODE}}|)
       (list @litchar|{{"op":"text","window":N,"node":ID}}|
             @litchar|{{"ok":true,"text":S,"protected":B,"selection":[A,C],"length":L}}|)
       (list @litchar|{{"op":"act","window":N,"node":ID,"action":S,"arg":V}}|
             @litchar|{{"ok":true}}|)
       (list @litchar|{{"op":"watch","window":N,"on":B}}|
             @litchar|{{"ok":true}}|))]

@itemlist[
 @item{The first request must be the hello. With a wrong token, or another request first, the door answers
       @litchar{refused} and closes; after a first line that is not a JSON object it closes and answers nothing. With a version it does not speak it answers @litchar{version}, with the ones
       it speaks in @litchar{"versions"}, and closes.}
 @item{@litchar{"client"} is what the client calls itself, and may be left out. The reply to a hello may take as long as a person takes to answer.}
 @item{@litchar{"pass"} is in the reply of a door that asks the person. With it in a later hello the same client comes in again without a question, as what it was let in to be. It may be left out, and one that
       this door did not give is as none. Tell it to nobody. @racket[door-connect] keeps it for the process.}
 @item{@litchar{"can"} is @litchar{["read"]} for a client that may not act, and @litchar{refused} is what one gets that was not let in.}
 @item{@litchar{NODE} is @litchar|{{"id":ID,"role":S,"control":S,"name":S,"value":V,"states":[S],"actions":[S],"bounds":[X,Y,W,H],"extras":{},"children":[NODE]}}|.
       A name or value that is not there is @litchar{null}. A tree request may name a @litchar{"node"}, and then the
       root of the reply is that node.}
 @item{In a text reply, @litchar{"selection"} and @litchar{"length"} are there for text a person can move through:
       the selection's two ends, equal when nothing is selected, and the length of the whole text. For a
       password's field @litchar{"text"} is @litchar{null}, @litchar{"protected"} is @litchar{true} and the other
       two are left out.}
 @item{An action's @litchar{"arg"} is a string, a number, @litchar{true}, @litchar{false}, @litchar{null}, or a
       list of two whole numbers, which the action gets as a pair.}
 @item{A failure is @litchar|{{"ok":false,"error":{"code":S,"message":S}}}|. The codes: @litchar{refused},
       @litchar{version}, @litchar{bad-request}, @litchar{unknown-op}, @litchar{no-such-window},
       @litchar{no-such-node}, @litchar{no-such-action}, @litchar{not-allowed}, @litchar{too-large}, when the reply would be
       longer than the 4 MB that a line may have, and @litchar{failed}, when the action itself raised. After a line that is not a JSON object the door answers @litchar{bad-request} and
       closes.}
 @item{After a @litchar{watch} request the door sends events too, between replies: @litchar|{{"event":"changed","window":N}}| and
       @litchar|{{"event":"closed","window":N}}|. An event has no @litchar{"id"} and no @litchar{"ok"}. At most one of a kind waits for each window.
       @litchar{"on"} may be left out; @litchar{false} ends it. A client that asks for none is sent none.}
 @item{@litchar{"operations"} in the hello's reply has the requests that this client may send, so that one written for a newer Rally can tell.}
 @item{A client that takes nothing of its reply for 30 seconds is let go.}]
