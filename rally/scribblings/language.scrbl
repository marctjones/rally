#lang scribble/manual
@; The language for interfaces (docs/LANGUAGE.md, rally #597). Included by rally.scrbl. Its programs are rally-demo/language/ and rally-demo/rhombus/,
@; which rally-tests/rally-language-*.rkt run.
@(require "program.rkt" "picture-evaluator.rkt"
          (for-label racket/base (only-in rally/language state derived window part each snapshot signal-of this-window in-background kept command step this-work this-document) rally
                     rally/documents rally/app rally/work rally/test racket/list racket/string))
@(define tut (picture-evaluator))
@(tut '(define (add! window title)
         (type! (find window #:name "New task") title)
         (press! (find window #:name "New task") 'enter)))
@(tut '(define (add-two! window) (add! window "Buy milk") (add! window "Call Ada")))
@(tut '(define (add-and-tick! window) (add-two! window) (click! (find window #:role 'checkbox #:name "Call Ada"))))

@title[#:tag "language" #:style 'toc]{The language: @tt{#lang rally}}
@declare-exporting[rally/language]

In plain Racket a program makes @tech{signals}, and passes on what they hold. In the language it keeps @deftech{state} and says what is shown for it. A
control follows whatever it reads, and one that is given state writes to it.

It is ordinary Racket underneath. A module in the language has all of @racketmodname[racket/base], @racketmodname[racket/list],
@racketmodname[racket/string] and @racketmodname[rally], with the same controls and the same options, and a module in plain Racket can require it and be required by
it. The other modules, such as @racketmodname[rally/documents], are required as anywhere. The language can also be written in the notation of Rhombus, without the parentheses: see @secref["language-rhombus"].

@local-table-of-contents[]

@section[#:tag "language-tasks"]{An application in three steps}

The programs are also in @filepath{rally-demo/language} of Rally's repository. To start one from there:

@verbatim|{racket rally-demo/language/tutorial-1.rkt}|

@subsection[#:tag "language-step-window"]{A window}

@program["../language/tutorial-1.rkt"]

@(tut '(picture 'rally-demo/language/tutorial-1 360 120 void #:open 'open-main-window))

A @racket[window] has a title, options and one element. It opens when the file is run, and the program ends when its last window is closed.

@subsection[#:tag "language-step-state"]{State, and what follows from it}

@program["../language/tutorial-2.rkt"]

@(tut '(picture 'rally-demo/language/tutorial-2 360 120 add-two! #:open 'open-main-window))

@itemlist[
@item{@racket[state] is what the program keeps. Its name is its value, and @racket[set!] changes it.}
@item{@racket[derived] is what follows from state. It can't be set.}
@item{The field is given @racketidfont{typed} itself. It shows it, and what a person types is its new value. So @racketidfont{add!} empties the field with
@racket[(set! typed "")].}
@item{The text and @racket[#:enabled?] are expressions over state, and follow it. It doesn't matter through how many functions they read it.
In place of @racket[#f], @racket[#:enabled?] can say why: @racket[(if (string=? typed "") (off-because "Nothing is typed yet") #t)] (@secref["why-off"]).}
@item{What a button does is a procedure, as in plain Racket: @racket[#:action add!], or @racket[(lambda () (set! typed ""))]. Written as @racket[#:action (set! typed "")]
it would happen at once, so that is an error when the program is compiled.}]

@subsection[#:tag "language-step-part"]{Parts, and an element for each item}

@program["../language/tutorial-3.rkt"]

@(tut '(picture 'rally-demo/language/tutorial-3 360 260 add-and-tick! #:open 'open-main-window))

@itemlist[
@item{A @racket[part] is a piece of an interface with a name and parameters. The state in it is its own: each task has its box.}
@item{@racket[each] makes an element for each item. The @racket[#:key] tells the items from each other, so that a task keeps its state while others come and go.}
@item{@racket[when] shows the button only while the box is ticked. @racket[if], @racket[cond], @racket[case] and @racket[unless] choose between elements in the same way.}]

For thousands of items use @racket[list-view], which makes only the rows in sight; @filepath{rally-demo/language/tasks.rkt} does.

@section[#:tag "language-forms"]{The forms}

@defform*[[(state name value)
           (state name #:from signal)]]{Keeps @racket[value] under @racket[name], at the top of a module, where all its windows share it, or in a window or a part, where each has its
own. The name is the value, and @racket[(set! name v)] changes it. An argument that is @racket[name] alone gives a control the state, so that it can write to it.
With @racket[#:from] it is a signal from elsewhere, such as one of @racket[setting].

Values are compared with @racket[equal?]. For one with thousands of things in it, a signal that compares with @racket[eq?] is faster: @racket[(state all #:from (signal first #:equal? eq?))].

State can't be set while something is being shown or derived: that is an error when it happens.}

@defform[(derived name value)]{A value that is worked out again when the state that it read has changed.}

@defform*[[(window title option ... definition ... element)
           (window (name parameter ...) title option ... definition ... element)]]{The first form is the window that opens when the file is run; a module has one at most. Another module, such as a test,
opens it with @racketidfont{open-main-window}, which the module then provides. The second form defines a procedure that opens such a window each time it is called, and returns it.

The options are those of @racket[open-window], which may follow state, and four more. They can name the window's own definitions.
@itemlist[
@item{@racket[#:menus], a menu bar}
@item{@racket[#:document], a @racket[document] of @racketmodname[rally/documents] that the window shows}
@item{@racket[#:focus], the element that has the focus at first}
@item{@racket[#:on-open], a procedure called when the window is open}]}

@defform[(part (name parameter ...) definition ... element)]{Defines a component. A parameter is written as a procedure's: @racket[x], @racket[[x default]] or @racket[#:x x]. It follows what the part is
given. For when to write one, and when a procedure, see @secref["language-part-or-procedure"]. A part that is given a state can set it: @racket[(part (stars value) (button "More" #:action (lambda () (set! value (add1 value)))))].}

@defform[(each ([x items]) #:key key option ... definition ... element)]{An element for each item of a list. @racket[key] is an expression over @racket[x], and must be different for each. The options are those of a
@racket[column] in which the elements stand.}

@defform[(snapshot value)]{The value of now, which isn't followed. A definition such as @racket[(define total (length tasks))] reads state once and would soon be wrong, so it is an error that offers
@racket[derived] and @racket[snapshot].}

@defform[(signal-of value)]{A signal of @racket[value], for a procedure of plain Racket that takes one. For a state it is the state's own, which can be set.}

@defidform[this-window]{The window, in what its body calls later, such as @racket[(lambda () (window-close! this-window))].}

@defproc[(in-background [work (-> any/c)] [#:done answer! (-> any/c any) void] [#:failed failed! (-> any/c any) raise]) (-> void?)]{Calls @racket[work] in a thread of its own, so that the windows stay
usable. Its result goes to @racket[answer!], and an exception to @racket[failed!]; state may be set in both. The procedure that it returns stops the work, and nothing is heard of it afterwards.

@racketblock[
(state answer "Not asked yet")
(define (ask!)
  (set! answer "Asking")
  (in-background (lambda () (sleep 2) "42")
                 #:done (lambda (found) (set! answer found))
                 #:failed (lambda (e) (set! answer (exn-message e)))))]}

@section[#:tag "language-kept"]{A whole application: undo, files and commands}

@program["../language/matters.rkt"]

@racket[kept] in place of @racket[state] gives undo and redo by name, and @racket[#:files] gives New, Open, Save and what is there again after a crash. The menus File, Edit and Commands come
by themselves. The language joins @racketmodname[rally/work] and @racketmodname[rally/app] for this; only a program with something kept or with a command loads them.
Rhombus's notation doesn't have these forms.

@defform[(kept name value maybe-label)
         #:grammar ([maybe-label (code:line) (code:line #:label label)])]{State of a window that has undo and goes into the window's file. It is read and set as @racket[state] is. It stands in a window's body only.

Each @racket[set!] is a step, called @racketidfont{Change} with the name, or by @racket[label]. What a person types or drags in one control is one step until something else changes.}

@defform[(command (name [thing kind prompt] ...) title option ... body ...)]{What a person can do. In a window's body it is in the menu Commands, on its keys, in the menu of each thing that it works on, and at the door. What it
needs and wasn't given is asked for. @racket[(name thing ...)] in the program does it, and @racket[name] alone is the command, as a button's @racket[#:action]. However much its body sets is one step with its title.
The options are those of the @racketidfont{command} of @racketmodname[rally/objects]; @racket[#:enabled?] can read state and the things.}

@defform[(step label maybe-group maybe-author body ...)
         #:grammar ([maybe-group (code:line) (code:line #:group group)] [maybe-author (code:line) (code:line #:author author)])]{What the body changes of what is kept is one step with this name. Steps in a row with an equal group are one. In a command's body it names
the command's step.}

@deftogether[(@defidform[this-work]{} @defidform[this-document]{})]{In a window with something kept: its @racket[work], which can be set, as with
@racket[(set! this-work (work-take-back this-work id))], and its @racket[document].}

A @racket[window] with something kept takes these options too:
@itemlist[
@item{@racket[#:files], the kinds of file that a person can save it as, and @racket[#:file-name], what the first Save proposes}
@item{@racket[#:own-file], in place of that: the name of one file that the program saves by itself, with @racket[#:folder] and @racket[#:earlier-copies?]}
@item{@racket[#:read] and @racket[#:write], the program's own form of file, and @racket[#:keep-steps?], whether the steps are in it}
@item{@racket[#:check], a procedure of the value that gives @racket[#f] or words that say what is wrong with it. Such a file isn't opened}
@item{@racket[#:on-load], a procedure called when the window shows another file or a new one, before anybody sees it}
@item{@racket[#:id], the application's, as in @racket[app]}]

A file is a line for each name with its value as Racket writes it, and is read as data. A structure in it has to be @racket[#:prefab]. A name that the file lacks begins with its first value.

A list of thousands that is edited in place is better as @racket[state] of its own: each change to something kept is a new value.

@section[#:tag "language-part-or-procedure"]{A part or a procedure}

Both make a piece of a window, and both can have @racket[state] of their own. They differ in what a parameter is. In a @racket[part] it follows what the part is given, so nearly each definition that uses it is a
@racket[derived]. In a procedure it is a plain value, and @racket[define] is right.

@itemlist[
@item{@bold{Write a part} when what it is given can change while it is shown, as the title of a task that can be renamed, or when it is to set a state that it is given.}
@item{@bold{Write a part} when the piece chooses between views by itself, with @racket[if], @racket[cond] or @racket[case] as its element. A procedure that does so has its elements made again at each change, and a field in them loses what is typed.}
@item{@bold{Write a procedure} when what it is given stays the same for as long as it is shown: an open file, a window's settings, a procedure to call, or an item whose key is all that tells it from the others.}]

A procedure for a book that stays the same, in a program with a state @racketidfont{size}:

@racketblock[
(define (book-view b)
  (define heading (string-upcase (book-title b)))
  (state open? #f)
  (column (text heading #:width (* 20 size))
          (button "Open" #:action (lambda () (set! open? #t)))
          (when open? (text (format "~a pages" (book-pages b))))))]

As a part it would need @racket[(derived heading (string-upcase (book-title b)))], though the heading never changes. The arguments of its controls follow state as everywhere: @racketidfont{size} here.
Only a @emph{definition} in a procedure should read no state. Nothing gets stale by it, but the whole piece is made again when that state changes, and its own state begins anew. Write @racket[derived] there too.

If you are unsure, write a part: it is never wrong, only longer.

@section[#:tag "language-mixing"]{Together with plain Racket}

A module of the language provides its state, parts and windows as any names. In a module of plain Racket the name of a state is its value at that moment, and a part is a procedure that returns an element.
To follow the state there, provide a signal: @racket[(define tasks-signal (signal-of tasks))].

A test opens the window and uses it as @racketmodname[rally/test] says:

@racketblock[
(require rackunit rally/test "tutorial-2.rkt")
(define w (open-main-window))
(type! (find w #:name "New task") "Buy milk")
(click! (find w #:role 'button #:name "Add"))
(check-equal? (length (find-all w #:name "1 to do, the last: Buy milk")) 1)]

@section[#:tag "language-mistakes"]{Mistakes that are found before the program runs}

Each is shown at its place in the file:

@itemlist[
@item{an option that a control, a part or a window doesn't have, with the one that was probably meant}
@item{a control without a name for a screen reader: give it @racket[#:name] or @racket[#:labelled-by]}
@item{a derived value that is set, or that a field is to write to}
@item{a definition that reads state once}
@item{an event that is given what is done at once, in place of a procedure}
@item{a text or a number where an element belongs}
@item{an @racket[each] without a key, a window without an element, and two windows that would open by themselves}]

What shows only when the program runs names a line too. For a value that an option doesn't take it is that of the control. For an error in what is shown or derived, also one that a procedure
called there raises, and for state that is set there, the message ends with @italic{in the expression at}, and the file, line and column. Where an exception is of a structure type of the
program's own that isn't transparent, its message stays as it is, and only Rally's log says so.

@section[#:tag "language-rhombus"]{In Rhombus's notation: @tt{#lang rally/rhombus}}

Rhombus is a language on Racket that is written with indentation and infix operators. A program in this notation needs it; no other program of Rally's does:

@verbatim|{raco pkg install rhombus-lib}|

This is the third step from above:

@rhombus-program["../rhombus/tutorial.rhm"]

The forms and the controls are the same ones. What differs is how they are written:

@itemlist[
@item{A name has @tt{_} for @tt{-} and no @tt{!}: @tt{text_field}. An option leaves out its @tt{?}: @tt{~enabled}. A predicate begins with @tt{is_}.}
@item{@tt{state name = value} and @tt{derived name = value}; @tt{:=} sets a state.}
@item{The children of a control stand in a block below it, and options in the parentheses or in the block.}
@item{@tt{snapshot(value)}, @tt{signal_of(value)} and @tt{in_background(work, ~done: f)}.}
@item{Rally's other modules are imported as @tt{rally/rhombus/grid}, @tt{rally/rhombus/documents} and so on.}
@item{Rhombus has lists of its own. The language makes Racket's of them for Rally's controls and procedures. A procedure of plain Racket gets what the program gives it, and there a
list is written @tt{PairList[...]}.}]

One file has one notation, and files in both can require each other: @filepath{rally-demo/rhombus/mixed.rkt} is such a program. Rhombus adds to a program's start, its memory and the size of its bundle;
@filepath{docs/LANGUAGE.md} in Rally's repository has the measurements.
