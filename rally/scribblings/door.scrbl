#lang scribble/manual
@; The door for scripts and models (rally #366): the application's side, the client's, the format, and what a client
@; can and cannot do. Nothing here is evaluated: opening a door listens on the machine that makes the manual.
@(require (for-label racket/base racket/contract/base json rally rally/grid rally/dock rally/documents rally/print (except-in rally/forms define-record text-value choice-value record-declaration?) (only-in rally/records define-record text-value choice-value record-declaration?) rally/transfer rally/system rally/owners rally/editor rally/draw rally/element rally/test rally/door rally/door-tools rally/door-client rally/door-mcp rally/dev))

@title[#:tag "door"]{A door for scripts and models}

A program can open a @deftech{door}: one documented way for another process, a script or a model, to ask it for something. By itself a door has
only the requests that the program declares (@secref["door-own"]).

A program can let clients have its windows too, to read what they mean, or also to do in them what a person could. Then the door serves the tree that assistive
technology is given, the one @racket[find] searches in a test, and runs the actions that tree offers. So a client sees and does what a person
with a screen reader can. The program turns that on with @racket[#:window-access]; without it a client gets nothing of the windows (rally #736).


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

@bold{What a client with the token can do.} Send the requests that the program declared. Of the windows, nothing, unless the program said more. With @racket[#:window-access 'read] a client can also

@itemlist[
 @item{list the windows the program named, with their titles and sizes;}
 @item{read each window's tree: every node's role, name, value, states, bounds and the names of its actions. That
       includes all text that is in view, and through a node's text, the whole text of a document that a text view shows.}]

With @racket[#:window-access 'act] it can also

@itemlist[
 @item{run any action a node offers: press a button, choose a row, set a field's text, open a menu, give something the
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
that with open eyes, or gives @racket['read] and no more, so that nothing in the windows can be pressed.

@bold{What an application's window shows can be written by others}: a letter, a web page, a shared document. A model that reads it may take
a sentence there for an instruction. The tools below tell the model that what is shown is data, which helps and is no guarantee. So
declare the few requests that a model needs rather than give it the windows. If it has them, let one that you have not watched read only, keep what may never be done by it in @racket[door-read-only], and have the program ask the person
with the system's own alert before it does what cannot be undone: an alert is not in the tree, and a client cannot answer it.

@section[#:tag "module-rally-door"]{Opening a door: @racketidfont{rally/door}}
@defmodule[rally/door]

A program that lets scripts and models ask it for something, and, if it says so, read its windows and act in them.

@racketblock[
(define window (open-window (column (button "Save" #:on-click save!)) #:title "Tasks"))
(define door (open-door (list window) #:name "Tasks" #:window-access 'act))]

@defproc[(open-door [windows (or/c (listof window?) (-> (listof window?)))]
                    [#:name name string? "rally"]
                    [#:directory directory path-string? (door-directory)]
                    [#:ask ask (or/c #f
                                     (-> string? (-> (or/c 'act 'ask 'read 'refuse) any) any)
                                     (-> string? (-> (or/c 'act 'ask 'read 'refuse) any) signal? any)) #f]
                    [#:operations operations (listof door-operation?) '()]
                    [#:window-access window-access (or/c #f 'read 'act) #f])
         door?]{
Opens a door to @racket[windows]: a list, or a procedure that gives the list as it is now, for a program whose windows
come and go. The procedure runs on the interface thread. A closed window in the list is left out.

@racket[operations] are requests of the program's own: @secref["door-own"]. @racket[window-access] says what clients may do with the windows themselves. With @racket[#f] nothing: the
door doesn't have Rally's requests for them. With @racket['read] they can read them, and all the text in them, and be told when they change. With @racket['act] they can also run any action in them. It is the most that any client gets;
@racket[ask] may let one in for less. A door with neither @racket[operations] nor @racket[window-access] would give nothing, and is an error.

@racket[name] is what clients call the program; it need not be unique. The door's file is written in @racket[directory]: by default the folder of this person's
doors, @racket[(door-directory)].

@racket[ask] is called on the interface thread when a client comes, unless it was let in before and shows the pass it got then. It gets the client's
name for itself, cut short and made fit to show, and a procedure to call once with the answer, from any thread and at any time: the client waits. The answer
holds for that client until the door closes, and a refusal for its name too. After three refusals the door asks no more, and refuses whoever is new.
A client may go before the person has answered. An @racket[ask] that takes a third argument gets a @racket[signal] that is @racket[#f] until then, and @racket[#t] once the client has gone or the
door is closed: take the question away. The next client is asked about, after half a second, so that a press meant for one question does not answer the next. When ten
clients in a row went without an answer, the door asks no more, as after three refusals. With an @racket[ask] of two arguments the next client waits until the old question is
answered (rally #650). Without @racket[ask] any client with the token comes in.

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

@section[#:tag "door-author"]{Who did it}

What a client does in a window, and what comes of its requests, is known as its doing. @racket[(current-author)] says so while the program's own code runs for it, such as an @racket[#:on-change]. In a text's history such an edit has the source @racket['person], so the person's Undo takes it
back, and the client as its author: @racket[history-node-author] tells it, and the kit's @racketidfont{history-list} shows the client's name.

@section[#:tag "door-own"]{Requests of the program's own: @racketidfont{rally/door-tools}}
@defmodule[rally/door-tools]

A program offers a client requests of its own: to read a document whole, or to change something, about which the person is asked (rally #649). It says what there is in a
module of its own, as plain data. This module loads no window, so the same declarations serve the program and the tools that a model gets.

@racketblock[
(code:comment "letters-tools.rkt")
(define read-letter
  (door-tool "read_letter" 'read
             #:description "Gives a letter whole. Use it when the person asks about one."
             #:inputs (hasheq 'type "object" 'required '("number")
                              'properties (hasheq 'number (hasheq 'type "integer" 'minimum 1)))))
(define offer-text
  (door-tool "offer_text" 'ask
             #:description "Offers the person a new text for the letter, and waits for the answer."
             #:inputs (hasheq 'type "object" 'required '("text")
                              'properties (hasheq 'text (hasheq 'type "string")))))]

The program says what each does, and opens its door with them:

@racketblock[
(open-door (list window) #:name "Letters" #:ask ask-person
           #:operations
           (list (door-operation read-letter
                                 (lambda (input caller) (letter-text (hash-ref input 'number))))
                 (door-operation offer-text
                                 (lambda (input caller)
                                   (sync (show-offer! (hash-ref input 'text))
                                         (wrap-evt (door-caller-gone caller)
                                                   (lambda (_) (hide-offer!) "nobody waits")))))))]

A model's host starts a program that you ship beside the application, and which has the same list:

@racketblock[
(serve-door "Letters" #:tools (list read-letter offer-text)
            #:server "letters" #:version "1.0")]

@defproc[(door-tool [name string?] [kind (or/c 'read 'ask 'act)] [#:description description string?] [#:title title (or/c #f string?) #f]
                    [#:inputs inputs (or/c door-inputs/c record-declaration?) (hasheq 'type "object" 'properties (hasheq))]
                    [#:needs needs (or/c 'read 'ask 'act) kind]) door-tool?]{Says what a request is. @racket[name] has letters, digits,
@litchar{_} and @litchar{-}, 64 at the most, and is none of Rally's own. @racket[description] is for the model: what it does and when to use it. Without @racket[title] the name is one.

@racket[kind] decides who may ask for it. One that @racket['read]s changes nothing. One that @racket['ask]s puts something to the person and waits for the answer: a client can be let in
for that and still do nothing by itself, and has one question open at a time, by however many connections. One that @racket['act]s changes something without a question. A client that may act may
also ask, and one that may ask may also read.

@racket[needs] keeps a request for clients that were let in for more than its kind: one that only gives something, but what not every reader should have, is a
@racket['read] that needs @racket['ask]. It stays a request that changes nothing, for a model too, and a client may have several running. It is never less than the kind.

@racket[inputs] is best a record's declaration (@racketmodname[rally/records]), the one that a form of the program shows: then the door makes the record, with all that the declaration checks, and the
operation gets it. A choice is said by its label, and a part with a default may be left out. As in the form, a text of one line has no line break, and a number no more decimals than it
is declared with. What a record cannot say, such as a list, is a JSON schema, and the operation gets a hash.

@racketblock[
(define-record offer [text "Text" (text-value)] [tone "Tone" (choice-value '(plain warm)) #:default 'plain])
(define offer-text (door-tool "offer_text" 'ask #:description "Offers a text." #:inputs offer-record))]}
@deftogether[(@defproc[(door-tool? [v any/c]) boolean?]
              @defproc[(door-tool-name [tool door-tool?]) string?]
              @defproc[(door-tool-title [tool door-tool?]) string?]
              @defproc[(door-tool-description [tool door-tool?]) string?]
              @defproc[(door-tool-kind [tool door-tool?]) (or/c 'read 'ask 'act)]
              @defproc[(door-tool-needs [tool door-tool?]) (or/c 'read 'ask 'act)]
              @defproc[(door-tool-inputs [tool door-tool?]) (or/c hash? record-declaration?)])]{What was said of it.}
@defproc[(door-tool-schema [tool door-tool?]) hash?]{Its inputs as a JSON schema, as a model's host gets them.}
@defthing[door-inputs/c flat-contract?]{A JSON schema of an object, as a hash. The door checks each request against it, so it takes only the words that the door knows: @tt{type}, @tt{enum}, @tt{minimum},
@tt{maximum}, @tt{minLength}, @tt{maxLength}, @tt{minItems}, @tt{maxItems}, @tt{items}, @tt{properties}, @tt{required}, and to say more @tt{title}, @tt{description} and @tt{default}. What
@tt{properties} does not name is refused, and so is everything in an object without @tt{properties}. A schema without a @tt{type} has the one that its other words speak of.}

@subsection{What the program does for them}
@declare-exporting[rally/door rally/extensions]

These are in @racketmodname[rally/door], and in @racketmodname[rally/extensions] for a program that has extensions and no door.

@defproc[(door-operation [tool door-tool?] [run (or/c command? (-> any/c door-caller? any))] [#:thread thread (or/c 'interface 'session) 'interface] [#:place place (-> any/c) _none]) door-operation?]{A
request with what it does. @racket[run] gets the input, a hash or a record, which has the form that @racket[tool] says, and who asked. It gives a string or another value that JSON can say. The message of an
@racket[exn:fail] that it raises is told to the client. It runs on the interface thread, or with @racket['session] on a thread of its own, where it may take long and must leave elements alone; that thread goes on when the door is closed, until @racket[run] is done. One that asks
always runs on a thread of its own.

@racket[run] may be a @racket[command] instead, with a tool that reads or acts. The tool then asks for just what the command takes: the key of a thing, and values (@secref["command-data"]). One that asks for something else is an error when the operation is made. The command runs from what
@racket[place] gives, on the interface thread, and the person is asked for nothing. While it is off, the client is refused with the code @tt{off} and the reason. A thing that it @racket[#:gives] comes back as @tt{{"key":1042,"label":"Invoice 1042"}}.}
@defproc[(command-door-tool [c command?] [#:kind kind (or/c 'read 'act)] [#:name name string? _id] [#:description description string? (command-help c)] [#:needs needs (or/c 'read 'ask 'act) kind]) door-tool?]{The tool that a command makes of itself, so that
@racket[(door-operation (command-door-tool send #:kind 'act) send)] is all there is to say. A model's host reads the tools from a module that loads no window, and never from the running program, so a program that ships such a host's server writes them out there with @racket[door-tool].}
@deftogether[(@defproc[(door-operation? [v any/c]) boolean?]
              @defproc[(door-operation-tool [operation door-operation?]) door-tool?])]{Whether @racket[v] is one, and what was said of it.}
@deftogether[(@defproc[(door-caller? [v any/c]) boolean?]
              @defproc[(door-caller-name [caller door-caller?]) string?]
              @defproc[(door-caller-gone [caller door-caller?]) evt?])]{Who asked. The name is what the client calls itself: show it, and let it decide nothing. The event is ready once the
client has gone or cancelled, or the door was closed: take the question away then, and do nothing on an answer that comes later. @racket[ask-choice] does both with the event as its
@racket[#:until].}

@bold{What you take on.} Rally keeps passwords and what is in @racket[door-read-only] from a client. Your own requests go round that: they give and do what your code says. So

@itemlist[
 @item{let a request read what its description says and no more, and keep secrets out of results and error messages;}
 @item{make what changes something an @racket['ask], and show the person exactly what will happen, in the program's own words;}
 @item{treat a client's texts as written by a stranger, also where you show them: a text can be as long as a line of the format, 4 MB, and can hold characters that turn the writing round, so
       cut it and set it apart from your own words;}
 @item{leave @racket[#:window-access] away when your requests are enough. With @racket['act] a client can press your buttons too, so a question to the person belongs in the system's
       alert (@racket[ask-choice]) or in a part marked @racket[door-read-only];}
 @item{a client may ask again as soon as it was answered, or when it went and came back. Count, if that would be a nuisance; closing the door ends it.}]

@section[#:tag "module-rally-door-client"]{A script's side: @racketidfont{rally/door-client}}
@defmodule[rally/door-client]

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
new text, @racket['replace-selection] with a string, @racket['set-selection] with a pair of positions, @racket['scroll-into-view],
@racket['set-scroll-offset] with a pair of whole points, @racket['realize-row] with a row's index and, where Return does something,
@racket['submit]. It returns
when the action has run. An action the node does not have raises @racket[exn:fail:door] with the code
@racket["no-such-action"] and the names of those it has. For something that is off and says why, the message begins with the reason, which is in the node's description too, and the step that would allow it is
among the node's actions (@secref["why-off"]). A door that doesn't let clients use the windows (@racket[open-door]'s @racket[#:window-access]) answers @racket["unknown-op"], and one that let
this client in only to read @racket["not-allowed"].}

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

The program's door must let its windows be read and used (@racket[open-door]'s @racket[#:window-access]). Put @exec{--read-only} in front of the name for a program that lets others only read: the model then gets no tool @tt{act}. @tt{Notes} is the name that the program gave its door; without a name it is the only door there is. For people who have no Racket, @exec{racket rally-tools/door-mcp-program.rkt} makes a program of
it, @tt{rally-door-mcp}, for the system that it is run on: @tt{claude mcp add notes -- /path/to/rally-door-mcp Notes}.

An application that was installed as a Flatpak cannot be reached so: it keeps its files, the door's among them, where a program outside does not look,
and its network is its own.

@defproc[(serve-door [name (or/c #f string?) #f] [#:directory directory path-string? (door-directory)]
                     [#:tools tools (listof door-tool?) '()] [#:window-access window-access (or/c #f 'read 'act) #f]
                     [#:server server string? "rally"] [#:version version string? "0.42"] [#:instructions instructions (or/c #f string?) #f]
                     [#:in in input-port? (current-input-port)] [#:out out output-port? (current-output-port)]) void?]{Serves
the tools for the program whose door has @racket[name], or the only one there is, until @racket[in] ends. It connects at the first call of a tool, and again when the program was started anew.

@racket[tools] are the program's own requests (@secref["door-own"]), which come first in the list. They are what is installed with this server: a running program or a document can add none. What they give
is marked as data for the model, like all else. @racket[window-access] adds tools for the program's windows: with @racket['read] @tt{windows}, @tt{tree}, @tt{text} and @tt{wait}, and with @racket['act] @tt{act} too. Give the same as the program gives
@racket[open-door]. It protects nothing: the door is what refuses. With neither tools nor access there would be none, which is an error. @racket[server], @racket[version] and @racket[instructions] are what the host is told of the
server; Rally's own instructions come after yours.}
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
             @litchar|{{"ok":true,"version":1,"application":NAME,"can":["read","ask","act"],"operations":[S]}}|)
       (list @litchar|{{"op":"windows"}}|
             @litchar|{{"ok":true,"windows":[{"window":N,"title":S,"active":B,"width":W,"height":H}]}}|)
       (list @litchar|{{"op":"tree","window":N}}|
             @litchar|{{"ok":true,"version":1,"window":N,"focus":ID,"root":NODE}}|)
       (list @litchar|{{"op":"text","window":N,"node":ID}}|
             @litchar|{{"ok":true,"text":S,"protected":B,"selection":[A,C],"length":L}}|)
       (list @litchar|{{"op":"act","window":N,"node":ID,"action":S,"arg":V}}|
             @litchar|{{"ok":true}}|)
       (list @litchar|{{"op":"watch","window":N,"on":B}}|
             @litchar|{{"ok":true}}|)
       (list @litchar|{{"op":NAME,"input":{}}}|
             @litchar|{{"ok":true,"result":V}}|))]

@itemlist[
 @item{The first request must be the hello. With a wrong token, or another request first, the door answers
       @litchar{refused} and closes; after a first line that is not a JSON object it closes and answers nothing. With a version it does not speak it answers @litchar{version}, with the ones
       it speaks in @litchar{"versions"}, and closes.}
 @item{A client may send requests ahead of the replies, 4 MB at most: one that sends more while a request runs is let go.}
 @item{@litchar{"client"} is what the client calls itself, and may be left out. The reply to a hello may take as long as a person takes to answer.}
 @item{@litchar{"pass"} is in the reply of a door that asks the person. With it in a later hello the same client comes in again without a question, as what it was let in to be. It may be left out, and one that
       this door did not give is as none. Tell it to nobody. @racket[door-connect] keeps it for the process.}
 @item{@litchar{"can"} is @litchar{["read"]} for a client that may only read, with @litchar{"ask"} and @litchar{"act"} where it may and there is a request for it, and @litchar{refused} is what one gets that was not let in.}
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
       @litchar{no-such-node}, @litchar{no-such-action}, @litchar{not-allowed}, @litchar{busy}, when the client has a question open already, @litchar{too-large}, when the reply would be
       longer than the 4 MB that a line may have, and @litchar{failed}, when the action itself raised. After a line that is not a JSON object the door answers @litchar{bad-request} and
       closes.}
 @item{After a @litchar{watch} request the door sends events too, between replies: @litchar|{{"event":"changed","window":N}}| and
       @litchar|{{"event":"closed","window":N}}|. An event has no @litchar{"id"} and no @litchar{"ok"}. At most one of a kind waits for each window.
       @litchar{"on"} may be left out; @litchar{false} ends it. A client that asks for none is sent none.}
 @item{@litchar{"operations"} in the hello's reply has the requests that this client may send, so that one written for a newer Rally can tell.}
 @item{A client that takes nothing of its reply for 30 seconds is let go.}]
