#lang scribble/manual
@(require (for-label racket/base racket/contract/base rally rally/grid rally/dock rally/documents rally/print rally/forms rally/transfer rally/system rally/owners rally/editor rally/draw rally/element rally/test))

@title[#:tag "services" #:style 'toc]{Outside the program's windows}

What a program shows and hears while the person is in another one, also when it has no window (see @racket[#:stay?] of
@racket[run-application]). All of it is in @racketmodname[rally/system], and to be called on the @tech{interface thread}. Not every desktop has each.

@local-table-of-contents[]

@section[#:tag "host-offers"]{What the desktop has}
@declare-exporting[rally/system]
@defmodule[rally/system #:no-declare]
@margin-note{Everything here may still change before the first stable release.}

@defproc[(host-offers? [service symbol?]) boolean?]{Whether this desktop has a service that not all have: @racket['global-keys],
@racket['notifications], @racket['tray], @racket['app-progress] or @racket['keep-awake]. It starts the window system.}

@section[#:tag "notifications"]{Notifications}
@declare-exporting[rally/system]
@margin-note{Everything here may still change before the first stable release.}

@racketblock[
(notify! (notification "Export finished" #:body "report.pdf"
                       #:action (action 'show "Show" #:run show-report)
                       #:actions (list (action 'open "Open Folder" #:run open-folder))))]

@defproc[(notification [title string?]
                       [#:body body string? ""]
                       [#:action action (or/c #f action?) #f]
                       [#:actions actions (listof action?) '()]
                       [#:id id (or/c #f symbol?) #f])
         notification?]{What the desktop is to show the person. @racket[action] runs when they click it, and each of @racket[actions] is a
button of it. They run as events of the program's, whether or not it has a window by then. A click does not bring a window to
the front by itself, except on macOS.

One with an @racket[id] takes the place of an earlier one with the same.

Windows shows no buttons and one notification at a time. There a click runs @racket[action], or without one the first of
@racket[actions]. Two or three buttons are as many as a desktop has room for.}
@defproc[(notify! [notification notification?]) boolean?]{Gives @racket[notification] to the desktop. The result is @racket[#f] when
it has none for this program. @racket[#t] does not say that the person sees it: they may have turned notifications off, and
macOS asks them the first time, so nothing important may depend on one.

macOS has them only for a program in an application bundle, and not for one started by @exec{racket}. On Linux the desktop
finds the program's name and icon by the @racket[#:id] of @racket[run-application].}
@defproc[(withdraw-notification! [notification notification?]) void?]{Takes it back, if it still shows.}
@deftogether[(@defproc[(notification? [v any/c]) boolean?]{}
              @defproc[(notification-title [notification notification?]) string?]{}
              @defproc[(notification-body [notification notification?]) string?]{}
              @defproc[(notification-action [notification notification?]) (or/c #f action?)]{}
              @defproc[(notification-actions [notification notification?]) (listof action?)]{}
              @defproc[(notification-id [notification notification?]) (or/c #f symbol?)]{})]{What it was made with.}

@subsection[#:style 'unnumbered]{Notifications, from @racketmodname[rally/test]}
@declare-exporting[rally/test]
@margin-note{Everything here may still change before the first stable release.}

@defproc[(headless-notifications) (listof notification?)]{Those that show, oldest first.}
@defproc[(headless-click-notification! [notification notification?] [button (or/c #f action?) #f]) boolean?]{The person clicks
@racket[notification], or its @racket[button], and it closes. The result is whether it showed and has such a button.}

@section[#:tag "tray"]{A tray icon}
@declare-exporting[rally/system]
@margin-note{Everything here may still change before the first stable release.}

@racketblock[
(set-tray! (tray #:icon 'add #:title "Notes"
                 #:menu (list new-note menu-separator (action 'quit "Quit" #:run quit-application!))))]

@defproc[(tray [#:icon icon (or/c icon-name? picture?)]
               [#:title title string?]
               [#:menu menu list? '()]
               [#:action action (or/c #f action?) #f])
         tray?]{The program's icon in the menu bar on macOS, the notification area on Windows and the panel on Linux.

An icon's name is drawn in the colour that is read there; a picture shows as it is. @racket[title] is what the pointer over it says, and
assistive technology. @racket[menu] has the entries of a @racket[bar-menu]: the icon's menu follows its actions and signals.
@racket[action] runs when the person clicks the icon, and the other mouse button then opens the menu. Without one a click opens it.}
@defproc[(set-tray! [tray (or/c #f tray?)]) boolean?]{Shows @racket[tray], in place of an earlier one, or with @racket[#f] none. The
result is @racket[#f] when the desktop has no place for one, as GNOME without an extension: a program must then be reachable in
another way, so ask before it closes its last window.}
@defproc[(tray? [v any/c]) boolean?]{}

@subsection[#:style 'unnumbered]{The tray icon, from @racketmodname[rally/test]}
@declare-exporting[rally/test]
@margin-note{Everything here may still change before the first stable release.}

@defproc[(headless-tray-menu) (or/c #f list?)]{The entries the icon's menu shows now, or @racket[#f] while there is no icon.}
@defproc[(headless-click-tray! [entry (or/c #f action?) #f]) boolean?]{The person clicks the icon, or chooses @racket[entry] in
its menu. The result is @racket[#f] when there is no icon, or no such entry that can run.}

@section[#:tag "app-progress"]{Progress on the program's icon}
@declare-exporting[rally/system]
@margin-note{Everything here may still change before the first stable release.}

@defproc[(set-app-progress! [value (or/c #f 'busy (real-in 0 1))]) boolean?]{Shows on the program's Dock or taskbar icon how far its
work is: a part of the whole, @racket['busy] when there is no telling, or @racket[#f] when nothing goes on. It may be called
as often as the work moves. The result is @racket[#f] when the desktop shows none.

On Windows the buttons of the windows that are open show it. On Linux KDE and Ubuntu do, for a program whose @racket[#:id] in
@racket[run-application] is that of an installed @filepath{.desktop} file, and @racket['busy] shows nothing.}

@subsection[#:style 'unnumbered]{Progress, from @racketmodname[rally/test]}
@declare-exporting[rally/test]
@margin-note{Everything here may still change before the first stable release.}

@defproc[(headless-app-progress) (or/c #f 'busy (real-in 0 1))]{What the icon shows, in whole hundredths.}

@section[#:tag "keep-awake"]{Staying awake}
@declare-exporting[rally/system]
@margin-note{Everything here may still change before the first stable release.}

A display goes dark, and the computer to sleep, when nobody has touched anything for a while. A program that shows a film or slides, or
works for long, says that it goes on:

@racketblock[
(define awake (keep-awake! #:reason "Showing slides"))
(code:comment "... and when the show is over")
(let-sleep! awake)]

@defproc[(keep-awake! [#:reason reason string?] [#:display? display? boolean? #t]) (or/c #f awake?)]{Keeps the display on until
@racket[let-sleep!], or with @racket[#:display? #f] only the computer awake, whose display may then go dark. @racket[reason] is
what the system says to a person who asks why. Several may hold at a time, and each is ended by itself. The end of the custodian
it was made under ends it too, and so does the end of the program.

The result is @racket[#f] when the desktop has no way to do it, as some window managers on Linux. A person who closes the lid or
chooses Sleep is still obeyed.}
@defproc[(let-sleep! [awake (or/c #f awake?)]) void?]{Ends it. For @racket[#f], and for one that has ended, it does nothing.}
@defproc[(awake? [v any/c]) boolean?]{}

@subsection[#:style 'unnumbered]{Staying awake, from @racketmodname[rally/test]}
@declare-exporting[rally/test]
@margin-note{Everything here may still change before the first stable release.}

@defproc[(headless-kept-awake) (listof (list/c string? (or/c 'display 'computer)))]{What is kept awake now, each with its reason,
the oldest first.}

@section[#:tag "global-keys"]{Shortcuts from other programs}
@declare-exporting[rally/system]
@margin-note{Everything here may still change before the first stable release.}

@racketblock[
(set-global-key! '(meta shift #\n) (action 'capture "New Note" #:run capture-note))]

@defproc[(set-global-key! [key any/c] [action action?]) boolean?]{Runs @racket[action] when the person presses @racket[key] in any
program, also while this one has no window (see @racket[#:stay?] of @racket[run-application]). The key is written as in
@racket[action], and must be one that types no text: a function key, or a key with a modifier besides Shift. Given again, it
gets the new action. To be called on the @tech{interface thread}.

The result is @racket[#f] when the system has no global shortcuts, or on Windows when another program has the key. On macOS two programs may
have the same key, and both hear it. On Linux @racket[#t] says only that the desktop has been asked: it shows the person the
shortcut with the action's title, and they may choose another key or none. It knows the program by its @racket[#:id], which must be
that of an installed @filepath{.desktop} file.}
@defproc[(remove-global-key! [key any/c]) void?]{Gives the key back.}
@subsection[#:style 'unnumbered]{Global shortcuts, from @racketmodname[rally/test]}
@declare-exporting[rally/test]
@margin-note{Everything here may still change before the first stable release.}

@defproc[(headless-global-key! [key any/c]) boolean?]{The person presses @racket[key] in another program. The result is whether this program
has it.}
