#lang scribble/manual
@(require (for-label racket/base racket/contract/base rally rally/door rally/door-tools rally/element rally/extensions rally-kit/main rally-kit/door-control rally-kit/scripting rally-kit/extension-control rally/objects rally/scripts rally-kit/script-maker))

@title{Other programs, extensions, and scripts}

Four things for the people who use an application and want more of it than its windows give: to let another program, such as an AI
assistant, use it; to add what somebody else wrote; to write commands that are run together; and to make such a script of what was done. Each is a module of its own, which @racketmodname[rally-kit/main] does not have, so an
application has them only when it asks for them. The first three are off until the person turns them on, and says yes to an alert that says what it means.

@section{Letting other programs in: @racketidfont{rally-kit/door-control}}
@defmodule[rally-kit/door-control]

The person's side of a door (@racketmodname[rally/door]). Put the switch in the settings and the sign at the top of each window:

@racketblock[
(define outside (make-door-control "Notes" (lambda () (list window)) #:operations (list read-note offer-note)))
(define window
  (open-window (column (door-sign outside) (notes-page) (door-switch outside))))]

@defproc[(make-door-control [name string?] [windows (-> (listof window?))]
                            [#:directory directory (or/c #f path-string?) #f]
                            [#:operations operations (listof door-operation?) '()]
                            [#:window-access window-access (or/c #f 'read 'act) #f]) door-control?]{A door that is closed, for the program
@racket[name] and the windows that @racket[windows] gives at the time. Whether it was open is not kept from one start of the application to the next.

When it is open, the person is asked about each program that comes, by the name that it gives itself, which nobody checks: it may do all that the program offers, or
less, or is refused. The answer holds until the door is closed. After three refusals nobody is asked any more.

@racket[operations] and @racket[window-access] are those of @racket[open-door]: requests of the program's own, and what others may do with the windows themselves, which is nothing unless you say so. One of the two is needed. The questions then say what a program
that is let in may do. Where it could act and could also only ask, the person chooses between these two, and cannot let it read alone: what it asks is answered each time anyway.}
@defproc[(door-control? [v any/c]) boolean?]{Whether @racket[v] is one.}
@defproc[(door-switch [control door-control?]) element?]{The switch: @italic{Let other programs use Notes}. Turned on, it asks first.}
@defproc[(door-sign [control door-control?]) element?]{A bar that shows while the door is open. It says which programs are in, and has a button that lets go of them all and closes the door.
A program that is in can read the switch and the sign and cannot use them.}
@deftogether[(@defproc[(door-control-open? [control door-control?]) signal?]
              @defproc[(door-control-clients [control door-control?]) signal?])]{Signals: whether the door is open, and the names of the programs that are in.}
@defproc[(door-control-close! [control door-control?]) void?]{Closes the door and lets go of all who are in.}

With @racket['act] as @racket[window-access] a program that was let in can do all that the person can do in the windows. Leave out of @racket[windows] what no other program should see, and put
@racket[door-read-only] around what only the person may use.

@section{Extensions: @racketidfont{rally-kit/extension-control}}
@defmodule[rally-kit/extension-control]

The person's side of extensions that nobody vouches for (@racketmodname[rally/extensions]). Put the switches in the settings and a frame where each shows:

@racketblock[
(define greeter
  (extension-offer (extension-digest folder) "Greeter"
                   (lambda (may) (start-extension file #:name "Greeter" #:operations operations #:may may))
                   #:operations operations))
(define control
  (make-extension-control "Notes" (lambda () (list window)) (list greeter)
                          #:allowed kept #:on-allowed keep!))
(define window
  (open-window (column (extension-switches control) (extension-frame control greeter))))]

@deftogether[(@defproc[(extension-offer [key string?] [name string?] [start (-> (or/c 'read 'ask 'act) extension?)]
                                        [#:operations operations (listof door-operation?) '()]) extension-offer?]
              @defproc[(extension-offer? [v any/c]) boolean?])]{An extension that the person can turn on. @racket[key] is what the answer is kept by: give it @racket[extension-digest] of the extension's files, so that one that was
changed is asked about again. @racket[start] starts it with what the person allowed. @racket[operations] are those it is started with: the question names them by their titles.}
@deftogether[(@defproc[(make-extension-control [application string?] [windows (-> (listof window?))] [offers (listof extension-offer?)]
                                               [#:allowed allowed (hash/c string? (or/c 'read 'ask 'act)) (hash)]
                                               [#:on-allowed on-allowed (-> hash? any) void]) extension-control?]
              @defproc[(extension-control? [v any/c]) boolean?])]{A control for these offers. @racket[allowed] is what the person allowed before, from an offer's key to a level: those start at once. @racket[on-allowed] is called with the new
table when that changes, for the application to keep.}
@defproc[(extension-switches [control extension-control?]) element?]{A switch for each. Turned on for the first time, it asks: all that the extension may do, or only what reads and what asks the person, or nothing. Under it stands why an
extension ended by itself. Turned off, the extension ends and the answer is forgotten.}
@defproc[(extension-frame [control extension-control?] [offer extension-offer?] [#:view view symbol? 'main] [#:kept-keys keys (listof any/c) '()]) element?]{The extension's view, and above it whose it is, whether it answers, and a button that ends it for now. Nothing while it is off.}
@defproc[(extension-running [control extension-control?] [offer extension-offer?]) signal?]{A signal of the extension while it runs, else @racket[#f]: for its commands, and for views at other places.}
@defproc[(extension-control-stop! [control extension-control?]) void?]{Ends them all, as when the application quits. What was allowed stays.}

@section{A scripting prompt: @racketidfont{rally-kit/scripting}}
@defmodule[rally-kit/scripting]

A console in which a person calls commands of the application, and combines them in a small language that looks like Racket:

@racketblock[
(define allowed? (setting 'scripting? #f #:contract boolean?))
(define scripting
  (make-scripting "Notes"
                  (list new-note send-note     (code:comment "commands that the menus have too")
                        (script-command 'notes note-titles #:help "The titles of all notes"))
                  (lambda () (list window))
                  #:on? (signal-peek allowed?)
                  #:on-change (lambda (on?) (signal-set! allowed? on?))))
(scripting-panel scripting)]

@verbatim|{> (for ([day '("Monday" "Tuesday")]) (new-note (text "Shopping, " day)))
> (send-note "Shopping, Monday")
> (length (notes))
2}|

The language is not Racket, and a script is not evaluated by Racket. It has numbers, texts, lists, procedures and loops, and the commands that you list; @tt{(help)} shows them all. It has no files, no
network, no other programs and no modules. What a command gives that is not a number, a text, true or false, a symbol or a list of these is a @italic{thing}: a script can name it and give it to another command, and not look into it. @racket[text] of a thing is @litchar{#<thing>}, or its name where the command says of which kind it is.
So @bold{what a script can do is what your commands do}. A command that writes to any file it is given, starts a program or evaluates text hands all of that to whoever gets the person to paste a script.

@defproc[(script-command [name symbol?] [proc procedure?] [#:arguments arguments (listof string?) '()] [#:help help string? ""]) script-command?]{A
command that scripts call by @racket[name], which is no word of the language, such as @tt{if}. @racket[proc] runs on the interface thread, as an action does, one call at a time. Check what it is given: it can be anything that a person can write.
@racket[arguments] and @racket[help] are what @tt{(help)} shows.}
@defproc[(script-command? [v any/c]) boolean?]{Whether @racket[v] is one.}

@defproc[(make-scripting [name string?] [commands (listof (or/c command? action? script-command?))] [windows (-> (listof window?))]
                         [#:place place (-> any/c) _first-window] [#:on? on? boolean? #f] [#:on-change on-change (-> boolean? any) void]
                         [#:history history (listof string?) '()]
                         [#:memory memory exact-positive-integer? (* 256 1024 1024)]) scripting?]{A scripting prompt for the
application @racket[name], whose alerts stand over one of @racket[windows]. @racket[on?] is whether the person turned it on before, and @racket[on-change] is called when they turn it on or off, so that the application can keep that.
@racket[history] is what was entered before, as for @racket[make-transcript].

A @racket[command] is called by its id, with what it takes in order: a thing by its key, as @tt{(send 1042)}, or as another command gave it, and then values, of which those at the end that have a default may be left out. The person is asked for nothing. A thing that it
@racket[#:gives] shows its key and label. It runs from @racket[place], which is asked each time, for an application that has several documents open. @racket[(current-author)] says meanwhile that a script asked. For what is no command of the menus there is @racket[script-command].

An @racket[action] among the @racket[commands] is called by its id, without arguments, and @tt{(help)} shows its title. One that is off ends the script with the reason that it gives (@racket[off-because]), and names the step that would allow it when
that is an action of the list too.

A script runs on a thread of its own, so the windows stay in use. It ends when the person stops it, when it takes more than @racket[memory] bytes, and when it prints more than 200,000 characters. Text of
more than one line that was pasted runs only after an alert asked about it.}
@defproc[(scripting? [v any/c]) boolean?]{Whether @racket[v] is one.}
@defproc[(scripting-switch [scripting scripting?]) element?]{The switch, for the settings: @italic{Scripting in Notes}.}
@defproc[(scripting-panel [scripting scripting?]) element?]{The console, with a button that stops a script while one runs. While scripting is off, the switch.
A program that came in by a door can read it and type nothing there.}
@deftogether[(@defproc[(scripting-on? [scripting scripting?]) signal?]
              @defproc[(scripting-running? [scripting scripting?]) signal?])]{Signals: whether it is turned on, and whether a script is at work.}
@defproc[(scripting-transcript [scripting scripting?]) transcript?]{What the console shows, as for @racket[console].}
@defproc[(scripting-run! [scripting scripting?] [text string?]) boolean?]{Runs @racket[text] as if the person had entered it, for a menu of the person's own scripts, and says whether it did: not while
scripting is off or another script is at work. It asks nothing, so give it only what the person chose to run.}
@defproc[(scripting-stop! [scripting scripting?]) void?]{Ends the script that is at work. What its commands did stays done; group them for Undo as you do for other actions.}

An application with this module is packed by @exec{raco rally-bundle} only when its description says @tt{(scripting #t)}.

@section{Scripts of what was done: @racketidfont{rally-kit/script-maker}}
@defmodule[rally-kit/script-maker]

@defproc[(script-maker [steps signal?] [commands (or/c (listof command?) (-> (listof command?)))] [#:on-make on-make (-> script? any)]) element?]{A control in which a person makes a script of what was done. They pick from the steps, choose for each thing whether it is always the same
or asked for, read the script, and give it a name. @racket[steps] is what @racket[steps-done] gives. @racket[on-make] gets the script, and can make a command of it with @racket[script->command] and keep it with @racket[script->data]. When it answers with an @racket[off-because], as for a name that is taken, the control shows the reason and keeps what was picked.

@racketblock[
(script-maker (steps-done opened) commands
              #:on-make (lambda (s) (signal-update! saved (lambda (all) (cons s all)))))]}
@defproc[(script->text [s script?] [commands (listof command?)]) string?]{The script in the language of the scripting prompt, as a definition that can be read, changed and run there. What it asks for are its arguments. Run so, each command is a step of its own.}
