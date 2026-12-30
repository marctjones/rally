#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base (only-in json write-json read-json) (except-in rally element?) (only-in rally/element element?) rally/objects rally/records rally/work rally/app rally/scripts rally/door rally-kit/scripting rally-kit/script-maker))
@(define ev (make-base-eval))
@(ev '(begin (current-environment-variables (environment-variables-copy (current-environment-variables))) (void (putenv "RALLY_HOST" "headless"))))
@(ev '(require rally rally/app rally/objects rally/forms rally/work rally/scripts))

@title[#:tag "scripts"]{Doing it again: scripts of commands}
@defmodule[rally/scripts]

What a person did with commands can be done again. Nothing has to be switched on first: a program knows afterwards which commands ran and on what. The person picks some of these steps, says what is to be asked each time,
and has a new @racket[command]. A @deftech{script} is a list of commands with what each is given. It has things by their keys (@secref["kinds"]), and never a click, a key press or a place on the screen.

@examples[#:eval ev #:label #f
  (struct matter (id title due open?) #:transparent)
  (define matter-kind
    (kind 'matter matter? #:label matter-title #:key matter-id
          #:find (find-in-work (lambda (all id) (hash-ref all id #f)))))
  (define one (need matter-kind "Which matter?"))
  (define put-off
    (change-command 'put-off "Put Off" #:takes (list one (value-need 'due "Until when?" (text-value)))
                    (lambda (all m due) (hash-set all (matter-id m) (struct-copy matter m [due due])))))
  (define close
    (change-command 'close "Close" #:takes (list one)
                    (lambda (all m) (hash-set all (matter-id m) (struct-copy matter m [open? #f])))))
  (define commands (list put-off close))
  (define o
    (app-open
     (app "Matters" #:id "org.example.matters" #:commands commands #:view (lambda (o) (text "Matters"))
          #:start (lambda () (hash 1 (matter 1 "Lease" "May" #t) 2 (matter 2 "Will" "June" #t))))))]

Somebody works with the program:

@examples[#:eval ev #:label #f
  (command-run-with put-off o (hash 'matter 1 'due "July"))
  (command-run-with close o (hash 'matter 1))
  (define steps (signal-peek (steps-done o)))
  (for/list ([s steps]) (cons (done-step-title s) (done-step-shown s)))]

Both steps become a script, which asks for the matter and always puts it off until July. As a command it goes into a menu, on a key, or to the scripting prompt:

@examples[#:eval ev #:label #f
  (define s (script-ask (steps->script "Put away" steps) 'matter #t))
  (define put-away (script->command s commands))
  (command-title put-away)
  (command-run-with put-away o (hash 'matter 2))
  (hash-ref (signal-peek (opened-value o)) 2)
  (map work-step-label (work-steps (signal-peek (opened-work o))))]

@racketmodname[rally-kit/script-maker] has a control in which a person does this.

@section[#:style 'unnumbered]{What was done}

@defproc[(steps-done [where (or/c opened? command-log? #f)] [state (or/c #f signal?) #f]) signal?]{A signal with a list of what was done, the newest first. For a window of an @racket[app] it takes the @racket[opened]. Any other program gives its
@racket[command-log] and the signal of its @racket[work], either of which can be @racket[#f].

In the list are the steps of the work, each by the commands that made it, and the commands that changed nothing in the work, such as one that sent a letter. A change that no command made, such as typing in a field, is there as made by hand.
What was taken back is not there, nor is a command that failed or was off. When a command runs others, only the first is there, since running it again runs these too.}
@defproc[(command-log [#:limit limit exact-positive-integer? 200] [#:here? here? (-> any/c any/c) (lambda (place) #t)]) command-log?]{Hears of every command that the program runs from now on, as long as the program holds it, and keeps the last @racket[limit]. @racket[here?] is asked
about the place that a command ran at, for a program with a log for each document. It is in memory alone, with the keys and labels of things and not the things.}
@deftogether[(@defproc[(command-log? [v any/c]) boolean?] @defproc[(command-log-clear! [log command-log?]) any])]{Recognizes one, and empties it, as when another file is shown.}
@deftogether[(@defproc[(done-step? [v any/c]) boolean?]
              @defproc[(done-step-title [step done-step?]) string?]
              @defproc[(done-step-shown [step done-step?]) (listof string?)]
              @defproc[(done-step-command [step done-step?]) (or/c #f symbol?)]
              @defproc[(done-step-author [step done-step?]) any/c]
              @defproc[(done-step-time [step done-step?]) real?])]{One thing that was done: what it is called; what it was done with, in words for a person; the command's id, or @racket[#f] when it was done by hand; who did it (@racket[current-author]); and when, in seconds.}

@bold{What a person typed for a command is among this.} Give a command that takes a password @racket[#:recorded? #f] (@racket[command]): then nothing that it was given is kept.
A program can say of a change that it makes by itself which command does the same, with @racket[call-as-command]. That is how typing in a field can be done again.

@section[#:style 'unnumbered]{A script}

@defproc[(steps->script [name string?] [steps (listof done-step?)]) script?]{Makes a script of these steps, in the order in which they were done. What each was given stays as it was. When a step was given what an earlier one of them made, the two are joined: the script makes a new
matter and then works on that one, whatever number it gets. For this the first command has to say what it @racket[#:gives].}
@deftogether[(@defproc[(script? [v any/c]) boolean?] @defproc[(script-name [s script?]) string?] @defproc[(script-id [s script?]) symbol?])]{A script, its name, and the name as one word, for a command.}
@defproc[(script-parts [s script?]) (listof script-part?)]{The things and values that it uses. A thing that several steps use is one part.}
@deftogether[(@defproc[(script-part? [v any/c]) boolean?]
              @defproc[(script-part-name [p script-part?]) symbol?]
              @defproc[(script-part-prompt [p script-part?]) string?]
              @defproc[(script-part-shown [p script-part?]) string?]
              @defproc[(script-part-ask? [p script-part?]) boolean?])]{One of them: its name; what a person is asked for it; what it was, in words; and whether it is asked for.}
@defproc[(script-ask [s script?] [part symbol?] [ask? boolean?]) script?]{The script, with this part asked for each time, or as it was.}
@defproc[(script-problems [s script?] [commands (listof command?)]) (listof (cons/c exact-nonnegative-integer? string?))]{The steps that can't be run with @racket[commands], each by its number from 0 and why: it was done by hand, or on something without a key, or there is no such
command. A script that has any does not run.}

@section[#:style 'unnumbered]{Running one}

@defproc[(script->command [s script?] [commands (or/c (listof command?) (-> (listof command?)))]
                          [#:id id symbol? (script-id s)] [#:title title string? _name] [#:keys keys (listof shortcut/c) '()] [#:icon icon (or/c #f icon-name?) #f] [#:help help string? ""]
                          [#:work work (or/c #f signal? (-> any/c (or/c #f signal?))) _work-of-the-window]
                          [#:author author (-> any/c) current-author]) command?]{A command that runs the script. It takes what the script asks for, the things first, so the first of them can be the one that the keyboard is on or whose menu was opened. It is
off, and says why, when the command that the script begins with is off for that thing. @racket[author] is asked at each run whose step it is, for a program that has names for the people who use it.

One that can't run, since it was saved by a version of the program that had another command, is a command too: it is always off and says why.}
@defproc[(script-run [s script?] [commands (listof command?)] [place any/c] [#:with with (hash/c symbol? any/c) (hasheq)]
                     [#:work work (or/c #f signal? (-> any/c (or/c #f signal?))) _work-of-the-window] [#:author author any/c (current-author)]) any]{Runs it from @racket[place]. @racket[with] has a value for each part that is asked for: a thing's key, or what @racket[command-run-with] takes. Gives what the last
command gave, or an @racket[off-because] that names the step which could not be done.

Only @racket[commands] can be run, so a program lists what a script may do. All that they change in the @racket[work] is one step, under the name of the script and of @racket[author]. When a step can't be done, or a command raises, the work is as it was before.
@bold{What a command did elsewhere is not taken back}, such as a letter that was sent; the reason names it. @racket[work] is the signal that has the work, or a procedure of the place that gives it; without one it is that of the @racket[app]'s window at @racket[place]. With @racket[#f] there is
none, and what was done stays done. @racket[author] is anything that @racket[work-change] takes.

A script that comes to run itself, by way of a command that was made of another one, is refused.

A program that is no @racket[app] tries a script by running it on a copy of its work. Give that run a @racket[place] of its own, and its @racket[command-log] a @racket[#:here?] that leaves that place out, or the trial is among what was done.}
@defproc[(script-result [s script?] [commands (listof command?)] [opened opened?] [#:with with (hash/c symbol? any/c) (hasheq)]) any/c]{The value that the script would lead to in this window, or an @racket[off-because]. Nothing is changed. All its commands have to be made by @racket[change-command], as nobody
can tell what another would do, and their kinds have to find things with @racket[find-in-work]. @racket[work-differences] says what is different.}

@section[#:tag "script-data" #:style 'unnumbered]{As data, and from an assistant}

@deftogether[(@defproc[(script->data [s script?]) hash?]
              @defproc[(data->script [data any/c]) script?])]{The script as @racket[write-json] takes it, to keep it, and back. @racket[data->script] looks at everything, and raises an @racket[exn:fail:command-input] in words that who wrote the data can use. The labels of things and what was typed are in the data, so ask before a script is sent to somebody.}
@defproc[(commands->data [commands (listof command?)]) (listof hash?)]{What somebody has to know who writes a script: for each command its id, title and help, and a schema of what it is given. A kind's @racket[#:key-help] is in it.}

An assistant's proposal is a script that nobody did yet. It needs a name and its steps:

@examples[#:eval ev #:label #f
  (define proposal
    (data->script
     (hasheq 'name "Everything until August"
             'steps (for/list ([id '(1 2)])
                      (hasheq 'command "put-off" 'with (hasheq 'matter id 'due "August"))))))
  (code:comment "shown to the person before anything is done")
  (work-differences (signal-peek (opened-value o)) (script-result proposal commands o))
  (code:comment "after a yes")
  (void (script-run proposal commands o #:author (author 'client "Assistant")))
  (let ([s (car (work-steps (signal-peek (opened-work o))))])
    (list (work-step-label s) (author-name (work-step-author s))))
  (window-close! (opened-window o))]

A step may also take what an earlier step made, as @racket[(hasheq 'step 1)], counted from 1. A key that is a symbol is written @racket[(hasheq 'symbol "x")]. For the door, make a @racket[door-tool] whose input is an object with @tt{name} and @tt{steps}, and give @racket[commands->data] in
another that only reads.
