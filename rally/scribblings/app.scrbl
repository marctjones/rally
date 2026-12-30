#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base racket/file (except-in rally element?) (only-in rally/element element?) rally/documents rally/objects rally/work rally/app rally/door rally-kit/scripting rally/platform/earlier-copies))
@(define ev (make-base-eval))
@(ev '(begin (current-environment-variables (environment-variables-copy (current-environment-variables))) (void (putenv "RALLY_HOST" "headless"))))
@(ev '(require rally rally/app rally/objects rally/work))

@title[#:tag "app"]{A whole application from its parts}
@defmodule[rally/app]

Most programs with files, undo and commands write the same lines to join them. @racket[app] writes these. The program says what it is about, how a file has it, what a
person can do to it, and what the window shows:

@examples[#:eval ev #:label #f
  (struct matter (id title) #:prefab)
  (define matter-kind
    (kind 'matter matter? #:label matter-title #:key matter-id
          #:find (find-in-work (lambda (all id) (hash-ref all id #f)))))
  (define delete
    (change-command 'delete "Delete Matter" #:takes (list (need matter-kind "Which matter?"))
                    (lambda (all m) (hash-remove all (matter-id m)))))
  (define (view o)
    (list-view #:name "Matters" #:grow 1
               #:source (signal-map (lambda (all) (list-source (hash-values all) #:key matter-id #:label matter-title))
                                    (opened-value o))))
  (define matters
    (app "Matters" #:id "org.example.matters"
         #:start (lambda () (hash 1 (matter 1 "Lease") 2 (matter 2 "Licence")))
         #:commands (list delete)
         #:view view))]

A program ends with @racket[(app-run matters)]. To look at it step by step:

@examples[#:eval ev #:label #f
  (define o (app-open matters))
  (command-run-with delete o (hash 'matter 2))
  (signal-peek (opened-value o))
  (map work-step-label (work-steps (signal-peek (opened-work o))))
  (signal-update! (opened-work o) work-undo)
  (window-close! (opened-window o))]

With @racket[#:keep] and @racket[in-files] it has a File menu, asks before changes are lost, and offers what was not saved after a crash. A longer example is
@filepath{rally-demo/apps/matters.rkt}.

@racket[app] is a function, and there is nothing to inherit from it. Each part is one that a program can use by itself, and an @racket[opened] has them all, for what @racket[app] doesn't do. It
suits a program where a file is one value, and a window shows one file. One that shows several documents in tabs, or that has more to save than its value, joins the parts itself, as
@filepath{rally-demo/apps/cardfile.rkt} does.

@section[#:style 'unnumbered]{The application}

@defproc[(app [name string?] [#:id id string?]
              [#:view view (-> opened? element?)]
              [#:start start (or/c #f (-> any/c)) #f]
              [#:keep keep (or/c #f store?) #f]
              [#:commands commands (or/c (listof command?) (-> opened? (listof command?))) '()]
              [#:menus menus (or/c #f (-> opened? (or/c #f list? menu-bar?))) #f]
              [#:width width real? 640] [#:height height real? 440]) app?]{An application, as a value. @racket[name] and @racket[id] are as for @racket[run-application].

@racket[start] gives the value of a new window, immutable, as @racket[work] takes it, or a @racket[work] that the program made, with a @racket[#:check] or an @racket[#:undo-wants] of its own. Without
@racket[start] there is no value and no Undo. @racket[keep] says where the value is kept.

@racket[view] is called once for each window and gives what it shows. @racket[commands] are those of the window: its menu Commands has them, their keys work, and so do right-clicks on the things that they take. A procedure
makes them for each window. @racket[menus] gives the menus after File and Edit instead of the menu Commands, each made by @racket[bar-menu], or a whole @racket[menu-bar] in place of all, or @racket[#f] for the menu Commands.}
@defproc[(app? [v any/c]) boolean?]{Recognizes one.}
@defproc[(app-run [app app?] [files (listof path-string?) '()] [#:settings settings (or/c #f action?) #f] [#:about about (or/c #f action?) #f]) boolean?]{Runs it as an
application of the desktop, as @racket[run-application] does, with a window for each file or a new one. Settings are kept from then on (@racket[keep-settings!]).}
@defproc[(app-open [app app?] [file (or/c #f path-string?) #f]) opened?]{Opens a window, on a file where one is given. A file that has a window already is not opened again, and nor is an application with one file of its own: that
window comes to the front.}
@defproc[(app-opened [app app?]) (listof opened?)]{The windows that are open, the one in front first. So a script and a door run their commands there:

@racketblock[
(define (front) (car (app-opened matters)))
(make-scripting "Matters" (opened-commands (front)) (lambda () (list (opened-window (front)))) #:place front)
(door-operation (command-door-tool delete #:kind 'act) delete #:place front)]}

@section[#:style 'unnumbered]{What a person can do}

@defproc[(change-command [id symbol?] [title string?] [change procedure?] [option any/c] ...) command?]{A @racket[command] that makes a new value of the old one. @racket[change] is called with the value and the things that the command takes, and
its result is the new value: one step, with the command's title, that Undo takes back. The options are those of @racket[command], but for @racket[#:run].

With @racket[#:gives], the kind of a thing, @racket[change] gives two values: the new value, and the thing that it made. A script can then go on with that thing (@racketmodname[rally/scripts]).

It works on the window it is run in, so one command serves them all. It goes wherever a command goes: into menus, to a script, to a door.}
@defproc[(change-command-result [command command?] [value any/c] [thing any/c] ...) any/c]{What the command would make of a value. Nothing is changed, so a test or a preview can ask.}
@defproc[(find-in-work [find (-> any/c any/c any/c)]) (-> any/c any/c any/c)]{For a @racket[kind]'s @racket[#:find]: @racket[find] is called with the value of the window that is asked in, and the key.}

@section[#:style 'unnumbered]{Where the value is kept}

@defproc[(in-files [#:read read (-> path? any)] [#:write write procedure?]
                   [#:filters filters (listof (list/c string? (listof string?))) '()]
                   [#:steps? steps? any/c #f] [#:file-name file-name (or/c #f string?) #f]
                   [#:value->data value->data (or/c #f (-> any/c any/c)) #f] [#:data->value data->value (or/c #f (-> any/c any/c)) #f]) store?]{In files that the person names. @racket[read] gives the value of a file and
@racket[write] is called with a value and a path; both raise when they can't, as for a @racket[document]. @racket[file-name] is what the first Save proposes.

@bold{The steps are not in the file}, since whoever gets it could read what was deleted. With @racket[steps?] they are: @racket[read] then gives two values, the value and the steps, and @racket[write] is called with the value, the path and the steps,
as @racket[work->steps-data] gives them, with @racket[value->data] and @racket[data->value]. The File menu then also has Save a Copy Without History.}
@defproc[(in-own-file [name string?] [#:read read (-> path? any)] [#:write write procedure?]
                      [#:folder folder (or/c #f path-string?) #f]
                      [#:earlier-copies? earlier-copies? any/c #f]
                      [#:steps? steps? any/c #f]
                      [#:value->data value->data (or/c #f (-> any/c any/c)) #f] [#:data->value data->value (or/c #f (-> any/c any/c)) #f]) store?]{In one file of the program's, in the folder of its data or in @racket[folder]. It is saved by itself half
a second after a change and when the window closes, and there is no File menu.

With @racket[earlier-copies?], copies of what it was are kept beside it (@racketmodname[rally/platform/earlier-copies #:indirect]); they hold what was deleted since. A file that can't be read is never written over: it gets another name, the
person is told, and chooses between the newest copy that can be read and a new start.}
@defproc[(store? [v any/c]) boolean?]{Recognizes what these two give.}

@section[#:style 'unnumbered]{One window}

@defproc[(opened? [v any/c]) boolean?]{Recognizes a window of an @racket[app] with all that was made for it.}
@deftogether[(@defproc[(opened-work [opened opened?]) signal?]{}
              @defproc[(opened-value [opened opened?]) signal?]{}
              @defproc[(opened-document [opened opened?]) (or/c #f document?)]{}
              @defproc[(opened-commands [opened opened?]) (listof command?)]{}
              @defproc[(opened-window [opened opened?]) (or/c #f window?)]{})]{Its @racket[work], in a signal, and the value in that, both @racket[#f] without a @racket[#:start]; its document, or @racket[#f] when nothing is kept; its commands; and the window,
@racket[#f] while @racket[#:view] and @racket[#:commands] are called, which is before there is one.}
@defproc[(opened-change! [opened opened?] [label string?] [change (-> any/c any/c)] [#:group group any/c #f] [#:author author (or/c #f string?) #f]) void?]{Changes the value, as one step, for what is no command, such as typing in a field: see @racket[work-change].}
@defproc[(opened-at [place any/c]) (or/c #f opened?)]{The one that an element, a window or @racket[(current-place)] is in.}
