#lang scribble/manual
@(require "../../rally/scribblings/constructor-entry.rkt"
          (for-label racket/base racket/contract/base rally rally/element rally/owners rally/test rally/prompt rally-kit/value-view rally-kit/failure-bar rally-kit/look-inside rally-kit/prompt-window))

@title{Looking into a program}

For whoever writes a program: what a value holds, what failed, and a place to try things while the program runs. Each is a module of its own.

@section{A value as a tree: @racketidfont{rally-kit/value-view}}
@defmodule[rally-kit/value-view]

@constructor-entry[(rally-kit/value-view value-view) ([v any/c]) element?]{Shows a Racket value as a tree that opens where a person opens it (rally #594): lists, vectors, hashes, sets, boxes, structs,
exceptions and signals show what is in them, and a contract is named where one is known. What is not open is not read. More than a hundred parts come in ranges, so a long list costs no
more than a short one. Given a signal, it shows what that holds now, and what was open stays open.

A struct is opened with the power of @racket[#:inspector], or of the current inspector: what is opaque to that stays closed. It does not know the names of its fields:
@racket[#:fields], a procedure, gives them for a value, or @racket[#f]. The other keywords are those of @racket[tree].}

@racketblock[(open-window (value-view (list 1 (hash 'a "b") #(x y))))]

@section{What failed, and what to do about it: @racketidfont{rally-kit/failure-bar}}
@defmodule[rally-kit/failure-bar]

An error in a program's callback is caught and logged, and the windows go on. With this the person hears of it, and chooses (rally #656).

@racketblock[
(define failed (make-failure-log))
(current-invoker (failure-log-invoker failed))      (code:comment "before the first window opens")
(open-window (column (failure-bar failed)
                     (button "Fetch" #:action (lambda () (call-retryable fetch-letters!)))))]

@constructor-entry[(rally-kit/failure-bar failure-bar) ([log failure-log?]) element?]{A bar that comes when something failed, and says what, and in whose part where the code has an owner (@racketmodname[rally/owners]).
@italic{Try Again} is there when that can be done; @italic{Skip} leaves it. With @racket[#:look-inside], a procedure of the failure, there is a button for that too. Failures come one after the other.}
@defproc[(failure-title [failure failure?]) string?]{What the bar says of it.}

It gives the names of @racketmodname[rally/element] that go with it as well, @racket[make-failure-log] and @racket[call-retryable] among them.

@section{A failure, opened: @racketidfont{rally-kit/look-inside}}
@defmodule[rally-kit/look-inside]

@defproc[(look-inside [failure failure?]) window?]{For @racket[#:look-inside] of @racket[failure-bar]: opens what was raised as a tree of values, and the inspector (@secref["inspector" #:doc '(lib "rally/scribblings/rally.scrbl")])
at the element whose code it was. It shows the program's data and where its code is, so it is for whoever writes the program.}
@defproc[(failure-facts [failure failure?]) hash?]{What it shows: what was raised, by which element, called for what, and in whose part.}

@section{A prompt in a window: @racketidfont{rally-kit/prompt-window}}
@defmodule[rally-kit/prompt-window]

@commandline{racket -l- rally-kit/prompt-window app.rkt argument ...}

runs your program as @exec{rally/live} does, with a second window (rally #474). What you type there is evaluated in the program as it runs, in the module @filepath{app.rkt}, as at the prompt
in the terminal (@secref["prompt" #:doc '(lib "rally/scribblings/rally.scrbl")]) and with the same commands. A picture shows as itself, and @litchar{,value} @italic{expression} shows a value as a tree. The window goes with the program's last one.

The windows wait for an evaluation, this one among them, so one that takes longer than ten seconds is ended. @litchar{,bg} has no limit. @exec{raco rally-bundle} refuses to pack it, and the client of a
door can read it and type nothing.

@defproc[(open-prompt-window [file path-string?] [#:seconds seconds (and/c real? positive?) 10]) window?]{The same window, from a program that @exec{rally/live} runs already. Names are those of the module in @racket[file].}
