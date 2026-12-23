#lang scribble/manual
@(require "../../scribblings/constructor-entry.rkt"
          (for-label racket/base racket/contract/base rally rally/draw rally/editor rally/element rally/test rally/rally-kit/main))

@title{rally-kit: controls made of Rally's parts}
@author{Marc Jones}

@defmodule[rally/rally-kit/main]

Controls that a few of Rally's parts make. Each is a function over the public names of @racketmodname[rally],
@racketmodname[rally/draw] and @racketmodname[rally/element], so each is also an example of how to make one. They take the
keywords every element takes, and where a value may change they take a @racket[signal] of it. The gallery
(@filepath{demo/gallery.rkt}) shows them all, with their code, on its pages of the kit.

Everything here may still change. The package ships inside the @tt{rally} package for now, so it is required as
@racketmodname[rally/rally-kit/main]; that path will change when the repository splits into packages.

@section{Commands}
@declare-exporting[rally/rally-kit/main]

@constructor-entry[(rally/rally-kit/command-palette command-palette) ([commands (or/c (listof action?) signal?)])
                   element?]{Every command of an application, found by typing. The commands are @racket[action]s, the ones the menu
bar and the toolbar have, so the palette knows their titles, icons and shortcuts. One that cannot run now is left out.

The palette takes no room where it is put, and opens near the top of the window while @racket[#:open?] holds, with nothing
typed. The focus stays in its field. Up, Down and the paging keys choose, Return or a click runs the command, and Escape or a
press elsewhere closes it. Closing calls @racket[#:on-dismiss], where the application sets its signal to @racket[#f]. A command
runs when the focus is back where it was, so an editing command such as Copy goes to the element the person was in.

@racket[#:rank] is given what is typed and an action, and answers how well they go together: a number, higher first, or
@racket[#f] to leave the action out. Those that go equally well keep their order.

@racketblock[
(define asking? (signal #f))
(column #:keys (hash '(meta shift #\p) (lambda () (signal-set! asking? #t)))
        (command-palette commands #:open? asking?
                         #:on-dismiss (lambda () (signal-set! asking? #f))))]}
@defproc[(command-rank [typed string?] [command action?]) (or/c #f real?)]{The palette's own order. Each word typed has to be
in the title, in either case. Titles that start with what is typed come first, then those with a word that starts with
each word typed.}

@section{Showing things}
@declare-exporting[rally/rally-kit/main]

@constructor-entry[(rally/rally-kit/badge badge) ([content (or/c string? exact-nonnegative-integer? signal?)])
                   element?]{A count or a word on a small round ground. A count above @racket[#:most] is shown as that number and a
plus sign. In a button its text is part of the button's name, so a screen reader says ``Inbox 3''.}

@constructor-entry[(rally/rally-kit/card card) ([child (or/c #f element?)] ...)
                   element?]{A column on a ground of its own. With an @racket[#:action] all of it is one button: one stop for Tab, with
a button's looks under the pointer, pressed and focused. Such a card only shows what is in it, so put no control in one. It is
named by its texts, or by @racket[#:name]. A wall of cards is a @racket[wrap-row] of them.}

@constructor-entry[(rally/rally-kit/avatar avatar) ([name string?])
                   element?]{A person's picture in a circle, or their @racket[initials] when there is none. A picture that is not square
is cut to its middle. A screen reader says the name.}
@defproc[(initials [name string?]) string?]{The first letter of the first word and of the last, in upper case.}

@constructor-entry[(rally/rally-kit/empty-state empty-state) ([title string?])
                   element?]{What stands where a list would be when there is nothing in it: an icon, the title, a longer
@racket[#:message] and a button for an @racket[#:action], in the middle of the room it has.}
@defproc[(list-or-empty [xs (or/c items? signal?)] [full element?] [empty element?]) element?]{Shows @racket[empty] while
there is nothing in @racket[xs], and @racket[full] otherwise. @racket[xs] is any items, such as @racket[mutable-items], or a
signal of them.}

@constructor-entry[(rally/rally-kit/quick-peek quick-peek) ([view element?])
                   element?]{A list, a tree or a grid, or a page with some, in which Space shows what a row stands for without
opening it. @racket[#:show] is given the value that the row with the focus presents, the item itself unless its source has a
@racket[#:presents], and gives an element, or @racket[#f] when there is nothing to show. The focus stays in the list, so the
arrows go on to the next row, and the preview with them. Space or Escape closes it, as does a press or the focus elsewhere.

@racketblock[
(quick-peek #:grow 1 #:show (lambda (letter) (letter-preview letter))
            (list-view #:source letters #:grow 1))]

Space stays the list's own while a name is being typed to find a row, and in a list of which several rows can be
selected. @racket[#:peek-keys] gives other keys.}

@section{Choosing}
@declare-exporting[rally/rally-kit/main]

@constructor-entry[(rally/rally-kit/segmented segmented) ([labels (listof string?)])
                   element?]{One of a few choices, all of them shown side by side. It is a radio group: one stop for Tab, at the
chosen one, where the arrows choose. @racket[#:selection] is the index of the chosen one, or @racket[#f].

@racketblock[
(segmented '("Day" "Week" "Month") #:name "Show" #:selection shown
           #:on-change (lambda (i) (signal-set! shown i)))]}

@constructor-entry[(rally/rally-kit/star-rating star-rating) () element?]{How many stars of @racket[#:most]. It too is a radio
group, whose choices a screen reader calls ``1 of 5'', ``2 of 5'' and so on. @racket[0] is no star yet, which a person cannot
choose. With @racket[#:read-only?] it is a picture with that name.}

@constructor-entry[(rally/rally-kit/check-list check-list) ([items (or/c list? items? signal?)])
                   element?]{Items of which any number are checked, in one stop for Tab: the arrows move, and Space, Return or a
click checks and unchecks. @racket[#:checked] is an immutable set of the items checked, or a signal of one, and
@racket[#:label] gives an item's words.}

@constructor-entry[(rally/rally-kit/property-list property-list) ([entries (listof (or/c property-row? property-group?))])
                   element?]{The settings of one thing, a label and a field each. The labels are @racket[#:label-width] wide.}
@deftogether[(@defproc[(property-row [label string?] [value any/c]
                                     [#:on-change on-change (or/c #f (-> any/c any)) #f]
                                     [#:choices choices (or/c #f (listof string?)) #f]
                                     [#:min min real? -inf.0] [#:max max real? +inf.0]
                                     [#:step step (and/c rational? positive?) 1]
                                     [#:decimals decimals exact-nonnegative-integer? 0]
                                     [#:slider? slider? boolean? #f]) property-row?]
              @defproc[(property-row? [v any/c]) boolean?]
              @defproc[(property-group [title string?] [rows (listof property-row?)] [#:open? open? boolean? #t]) property-group?]
              @defproc[(property-group? [v any/c]) boolean?])]{One setting, and several under a title that opens and closes
them. @racket[value] is a value or a signal of one, and it says what the field is: a boolean a check box, a string a text field,
a number a number field, or a slider with @racket[#:slider?]; with @racket[#:choices] it is a choice among those. A change by the
person calls @racket[#:on-change].

For a page of a program's settings, let each value be a @racket[setting], which is a signal that @racket[keep-settings!] keeps
on disk:

@racketblock[
(define font-size (setting 'font-size 14 #:contract (integer-in 6 72)))
(property-list
 (list (property-row "Font size" font-size #:min 6 #:max 72
                     #:on-change (lambda (n) (signal-set! font-size n)))))]}

@constructor-entry[(rally/rally-kit/color-picker color-picker) () element?]{Swatches, a slider for each of red, green and
blue, and the hexadecimal value, all of one colour. @racket[#:value] is a colour or a signal of one, and @racket[#:on-change]
gets @racket["#RRGGBB"]. @racket[#:colors] gives other swatches, each a name and a colour.}

@constructor-entry[(rally/rally-kit/calendar date-picker) () element?]{A button that shows a date, and opens a
@racket[calendar] to choose another. @racket[#:value] is a @racket[date], @racket[#f] for none yet, or a signal of either, and
@racket[#:on-change] gets the date chosen.}
@constructor-entry[(rally/rally-kit/calendar calendar) () element?]{A month of days, with buttons for the month before and the one
after. The arrows go by day and by week, Page Up and Page Down by month, Home and End to the ends of the week, and Return or a
click chooses. The week starts where the person's settings say, and a screen reader says each day as a whole date.}
@defproc[(day [year exact-integer?] [month (integer-in 1 12)] [day (integer-in 1 31)]) date?]{A date, as the two take and give
them. Of a @racket[date] made in another way only the year, the month and the day count.}

@constructor-entry[(rally/rally-kit/accent-picker accent-picker) () element?]{Swatches for the colour that a program's main
buttons, marks and selections have. The first stands for the usual one: @racket[#:value] is @racket[#f] for that, or a colour, or
a signal of either, and @racket[#:on-change] gets @racket[#f] or @racket["#RRGGBB"]. @racket[#:usual] is the colour the first
swatch shows, and @racket[#:colors] gives others than the kit's eight, each a name and a colour.}
@defproc[(accented-theme [look system-look?] [accent (or/c #f color/c)]
                         [#:density density (or/c 'compact 'normal 'touch) 'compact]) theme?]{The @racket[system-theme] of
@racket[look], with this accent in place of the desktop's. The accent is taken darker or lighter until text on it can be read, and a
theme of high contrast has none.}
@constructor-entry[(rally/rally-kit/accent-picker theme-preview) ([theme (or/c theme? signal?)] [child (or/c #f element?)] ...)
                   element?]{A few controls in a theme of their own, whatever the window's, or what it is given. With a signal of a
theme it changes as the theme does.

@racketblock[
(define accent (setting 'accent #f #:contract (or/c #f string?)))
(define theme (signal-map (lambda (c) (accented-theme look c)) accent #:equal? eq?))
(column (accent-picker #:value accent #:on-change (lambda (c) (signal-set! accent c)))
        (theme-preview theme))]}

@constructor-entry[(rally/rally-kit/shortcut-recorder shortcut-recorder) () element?]{A button that takes the next keys
pressed as a shortcut. @racket[#:value] is a key spec, as @racket[#:keys] takes, or @racket[#f], and @racket[#:on-change] gets
the new one. Escape leaves what there was, and Tab goes on.}

@section{Numbers}
@declare-exporting[rally/rally-kit/main]

@constructor-entry[(rally/rally-kit/chart chart) ([data (or/c (listof (cons/c string? real?)) signal?)])
                   element?]{Bars, or a line with @racket[#:kind] @racket['line], of values that each have a label, with their
axis. The pointer picks out the value under it, and a screen reader says them all.}
@constructor-entry[(rally/rally-kit/chart sparkline) ([numbers (or/c (listof real?) signal?)])
                   element?]{A small line of numbers, to stand in a text or a table.}
@constructor-entry[(rally/rally-kit/chart progress-ring) ([value (or/c #f (real-in 0 1) signal?)])
                   element?]{How far work has come, as a ring; @racket[#f] while that is not known.}

@section{While something loads}
@declare-exporting[rally/rally-kit/main]

@deftogether[(@constructor-entry[(rally/rally-kit/loading loading-lines) ([n exact-positive-integer?]) element?]
              @constructor-entry[(rally/rally-kit/loading loading-rows) ([n exact-positive-integer?]) element?])]{The outline of
what is to come: lines of text, or rows of a list with a circle at the start. A light goes over it, but not in a theme for
reduced motion. A screen reader hears its @racket[#:name], or that something is loading, and nothing of the shapes.

@racketblock[
(task-view folder read-letters
           #:pending (lambda () (loading-rows 5))
           #:done letters-list
           #:failed (lambda (e) (text (exn-message e))))]}
@constructor-entry[(rally/rally-kit/loading loading-shape) () element?]{One such shape, to make other outlines of. It is 12
pixels high and as wide as there is room, unless @racket[#:height] and @racket[#:width] say otherwise.}

@section{Messages and places}
@declare-exporting[rally/rally-kit/main]

@constructor-entry[(rally/rally-kit/info-bar info-bar) ([message (or/c string? signal?)])
                   element?]{A message about what a page shows, which stays until it is dealt with. It comes and goes with
@racket[#:visible?], as any element does, and never takes the focus. A screen reader says it when it comes or changes: an
error at once, the others when it has finished what it is saying. With @racket[#:on-dismiss] it has a button to close it,
where the application makes it go; @racket[#:action] gives it another button.}

@constructor-entry[(rally/rally-kit/notice-area notice-area) ([current (or/c #f notice? signal?)] [page element?])
                   element?]{The page, and over its lower edge a short message about what was just done, with a button that takes
it back. @racket[current] is the @racket[notice] to show, or @racket[#f]; the next one takes the place of the one shown. The
page keeps its room and stays in use, and the focus stays where it is. A screen reader says the notice.

It leaves by itself after its time, but not while the pointer or the focus is on it. Then, and when the person closes it,
@racket[#:on-dismiss] is called, where the application sets its signal to @racket[#f]. Since it goes, what it offers has to be
found elsewhere too, as Undo is in the Edit menu.

@racketblock[
(define said (signal #f))
(notice-area said (letters-page)
             #:on-dismiss (lambda () (signal-set! said #f)))
(signal-set! said (notice "3 letters deleted" #:undo put-them-back))]}
@deftogether[(@defproc[(notice [text string?] [#:undo undo (or/c #f (-> any)) #f] [#:time time (or/c #f (>/c 0)) 8000]) notice?]
              @defproc[(notice? [v any/c]) boolean?])]{What a @racket[notice-area] shows. With @racket[undo] it has an Undo button,
which closes the notice and calls it. @racket[time] is how long it stays, in milliseconds; with @racket[#f] it stays until it is closed.}

@constructor-entry[(rally/rally-kit/breadcrumb breadcrumb) ([places (or/c list? signal?)])
                   element?]{The way to the place that is shown, from the outermost. Each place is a button that calls
@racket[#:on-go] with it, but for the last, which is where the person is. @racket[#:label] gives a place's words. Of more than
@racket[#:most] places, or more than there is width for, the first and the last ones show, and the others are in a menu
between them.}

@include-section["console.scrbl"]

@section{Pages}
@declare-exporting[rally/rally-kit/main]

@constructor-entry[(rally/rally-kit/nav-sidebar nav-sidebar) ([pages (listof tab?)])
                   element?]{The sections of a window in a list at one side, and the chosen one's page beside it, with a divider
that can be moved. The pages are @racket[tab]s, as for @racket[tabs]. A page is made the first time it is shown and then kept.
@racket[#:selection] is the index of the one shown, and @racket[#:sidebar-width] how wide the list is at first.

@racketblock[
(nav-sidebar (list (tab "General" (lambda () (general-page)) #:icon 'settings)
                   (tab "Accounts" (lambda () (accounts-page)))))]}

@constructor-entry[(rally/rally-kit/pager pager) ([pages (listof (or/c element? (-> element?)))])
                   element?]{Pages shown one at a time, with a button back, one forward and a dot for each. The dots are a radio
group, and Page Up and Page Down turn the page too. A screen reader hears which page of how many.}

@constructor-entry[(rally/rally-kit/wizard wizard) ([steps (listof wizard-step?)])
                   element?]{A task done one step at a time. Next waits until the step shown is complete, and on the last step it is
Finish, which calls @racket[#:on-finish]. With @racket[#:on-cancel] there is a Cancel button. Steps are kept, so Back finds what
was entered, and Back and Next put the focus in the step they show. @racket[#:selection] is the index of the step shown.}
@deftogether[(@defproc[(wizard-step [title string?] [make (-> element?)] [#:complete? complete? (or/c boolean? signal?) #t]) wizard-step?]
              @defproc[(wizard-step? [v any/c]) boolean?])]{One step of a @racket[wizard]: its title, what makes its page, and
whether what it asks for has been given.}

@section{Focus mode}
@declare-exporting[rally/rally-kit/main]

One pane of a @racket[dock], with the others out of the way or dimmed. The application keeps the whole layout, and what
leaving focus mode brings back is as it was:

@racketblock[
(define alone (signal #f))   (code:comment "the pane to be alone with, or #f")
(dock #:layout (signal-map (lambda (l id) (if id (dock-solo l id) l)) layout alone)
      #:on-edit (lambda (e)
                  (define change (if (signal-peek alone) dock-solo-apply dock-apply))
                  (signal-update! layout (lambda (l) (change l e))))
      #:pane pane-of)]

@defproc[(dock-solo [layout dock-layout?] [pane (not/c #f)]) dock-layout?]{The layout with this pane alone. The others are in
a side panel that is closed, so the dock keeps them with their scroll and their caret. A layout that does not have the pane is
given back as it is.}
@defproc[(dock-solo-apply [layout dock-layout?] [edit dock-edit?]) dock-layout?]{The whole layout after an edit that was made
while one pane of it is alone: closing the pane counts, and moving or splitting changes nothing.}
@constructor-entry[(rally/rally-kit/focus-mode dimmed) ([child (or/c #f element?)] ...) element?]{A column that is faint and
nearly grey while @racket[#:dimmed?] holds, for what stays in view beside the pane that is worked in. It can still be used.}

@section{History}
@declare-exporting[rally/rally-kit/main]

The changes that led to what is shown. Each control is given an @racket[editor-state], or for data that is no text a pair of a
@racket[history?] and the current value, or a signal of either.

@constructor-entry[(rally/rally-kit/history-list history-list) ([current (or/c editor-state? (cons/c history? any/c) signal?)])
                   element?]{The changes, newest first, with who made each, and a button that undoes the one chosen, whoever made
it and whatever came after. The later changes that build on it go with it: they are marked in the list, and the button counts
them. @racket[#:on-undo] is called with the step, and undoes it with @racket[#:dependents] @racket['with]. Undone changes leave the list.

@racket[#:chosen] is the step chosen, or @racket[#f], and @racket[#:on-choose] hears of a choice. @racket[#:queue] leaves only the
changes that an @racket[undo-queue] of the history wants, such as a program's. @racket[#:who] gives a source's name; the source
@racket['person] is ``You''. With @racket[#:when], which is given a step's time, there is a column for that.

@racketblock[
(define chosen (signal #f))
(define letter
  (text-view document #:overlay (history-marks document chosen)
             #:on-change (lambda (d tr) (signal-set! document d))))
(row letter
     (history-list document #:chosen chosen
                   #:on-choose (lambda (step) (signal-set! chosen step))
                   #:on-undo (lambda (step)
                               (text-view-dispatch! letter
                                 (undo-at-transaction (signal-peek document) step
                                                      #:dependents 'with)))))]}
@constructor-entry[(rally/rally-kit/history-list undo-step-button) ([current (or/c editor-state? (cons/c history? any/c) signal?)]
                                                                    [step (or/c #f exact-nonnegative-integer? signal?)])
                   element?]{The list's button by itself, for one step, as beside a message in which a program says what it did. It
counts the changes that would go, and is not enabled once the step is undone.}
@defproc[(history-marks [current (or/c editor-state? signal?)] [step (or/c #f exact-nonnegative-integer? signal?)]) signal?]{An
@racket[#:overlay] for a @racket[text-view] that marks what undoing the step, with those that build on it, would take away or
change; a line stands where it would only put text back.}
@defproc[(mark-places [places (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))]) (-> gfx? procedure? any)]{An
@racket[#:overlay] that marks these places, as @racket[change-places] gives them.}

@constructor-entry[(rally/rally-kit/history-slider history-slider) ([current (or/c editor-state? (cons/c history? any/c) signal?)])
                   element?]{A slider back through the changes, from the start at its left end to the present at its right, with who
made the change it is at and what it was. A recorded undo is a change like another here.

@racket[#:on-show] is called with the @racket[history-moment] to show, or @racket[#f] for the present. Its @racket[history-moment-value] is an
earlier editor state, or an earlier value for other data, and is to look at: the slider changes nothing. While the past is shown
others may go on editing. The slider then stays at its change, unless an undo takes that away, which brings back the present.
@racket[#:who] and @racket[#:when] are as for @racket[history-list].

@racketblock[
(define then (signal #f))
(column (history-slider document #:on-show (lambda (m) (signal-set! then m)))
        (text-view (signal-map (lambda (d m) (if m (history-moment-value m) d)) document then)
                   #:read-only? (signal-map history-moment? then)
                   #:overlay (signal-map (lambda (m)
                                           (and m (history-moment-back m)
                                                (mark-places (change-places (history-moment-back m)))))
                                         then)
                   #:on-change (lambda (d tr) (signal-set! document d))))]}

@section{The kit's words}
@declare-exporting[rally/rally-kit/main]

@defparam[current-kit-words words kit-words/c]{The words to say in place of the English ones, as @racket[current-words] is for
Rally's. A word it leaves out is said in English. Set it before the first window opens.}
@defthing[english-kit-words kit-words/c]{All of the kit's words, each by its name.}
@defthing[kit-words/c flat-contract?]{An immutable hash from names in @racket[english-kit-words] to strings. A text has @tt{~a} where
the English one has, as often.}
@defproc[(kit-word [name symbol?] [what string?] ...) string?]{The word with this name, in the words that are current. Where its
text has @tt{~a}, each @racket[what] goes in, in order.}
