#lang scribble/manual
@(require "../../rally/scribblings/constructor-entry.rkt" "../../rally/scribblings/version.rkt"
          (for-label racket/base racket/contract/base rally rally/draw rally/editor rally/element rally/test rally-kit/main))

@title[#:version rally-version]{rally-kit: controls made of Rally's parts}
@author{Marc Jones}

@defmodule[rally-kit/main]

Controls that a few of Rally's parts make. Each is a function over the public names of @racketmodname[rally],
@racketmodname[rally/draw] and @racketmodname[rally/element], so each is also an example of how to make one. They take the
keywords every element takes, and where a value may change they take a @racket[signal] of it. The gallery
(@filepath{rally-demo/gallery.rkt}) shows them all, with their code, on its pages of the kit.

Everything here may still change. It comes with the @tt{rally} package, and is required as @racketmodname[rally-kit/main].

@section{Commands}
@declare-exporting[rally-kit/main]

@constructor-entry[(rally-kit/command-palette command-palette) ([commands (or/c (listof action?) signal?)])
                   element?]{Every command of an application, found by typing. The commands are @racket[action]s, the ones the menu
bar and the toolbar have, so the palette knows their titles, icons and shortcuts. One that cannot run now is left out, unless it says why with an @racket[off-because]: then it comes after the others, dimmed, with the
reason at the end of its row. Choosing it shows the reason and the step that would allow it.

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

@constructor-entry[(rally-kit/picker picker) ([step (or/c picker-step? (-> picker-step?))])
                   element?]{One of many things, found by typing: a file to open, a heading to go to, a value for a command. It takes no room
where it is put, and opens near the top of the window while @racket[#:open?] holds. The focus stays in its field; Up, Down and the
paging keys move in the list, Return or a click chooses, and Escape or a press elsewhere closes it, which calls @racket[#:on-dismiss]. What it
asks is a @racket[picker-step]. A procedure that makes the step is called each time the picker opens. @racket[command-palette] is a picker over
actions.

@racketblock[
(define asking? (signal #f))
(define found (arriving-items))
(picker (lambda ()
          (items-fetch! found (lambda (arrive!) (for ([f (in-directory folder)]) (arrive! f))))
          (picker-step found #:title "Open a file" #:label file-name #:detail folder-name
                       #:on-choose open-file!
                       #:row-actions (lambda (f) (list (action 'beside "Open beside" #:keys '((meta enter))
                                                               #:run (lambda () (open-beside! f)))))))
        #:open? asking? #:on-dismiss (lambda () (signal-set! asking? #f)))]}
@defproc[(picker-step [items (or/c items? signal?)] [#:title title string?] [#:prompt prompt string? title]
                      [#:key key (-> any/c any/c) values] [#:label label (-> any/c string?) (lambda (v) (format "~a" v))]
                      [#:icon icon (-> any/c any/c) (lambda (v) #f)] [#:detail detail (-> any/c (or/c #f string?)) (lambda (v) #f)]
                      [#:enabled? enabled? (-> any/c (or/c boolean? off-because?)) (const #t)]
                      [#:rank rank (or/c #f (-> string? any/c (or/c #f real?))) (lambda (typed v) (text-rank typed (label v)))]
                      [#:on-choose on-choose (-> any/c any) void] [#:row-actions row-actions (or/c #f (-> any/c (listof action?))) #f]
                      [#:on-type on-type (or/c #f (-> string? any)) #f] [#:empty empty string? "Nothing found"]) picker-step?]{
A question for a @racket[picker]. @racket[items] is a list, any items, or a signal of either. Rows show as they come from @racket[arriving-items]
or a list that changes, each in its place by @racket[rank], while the row the person moved to stays theirs. @racket[title] is what the window and,
unless @racket[prompt] says otherwise, the field are called. @racket[key] tells one item from another, as in an item source. A row has
@racket[label], @racket[icon], and @racket[detail] at its end, such as a path or a count.

@racket[on-choose] is given the item, and what it gives says what comes next. Another @racket[picker-step] is asked in the same place, and
Backspace in its empty field, or the button above it, goes back to this one as it was left. A procedure of no arguments is called when the
picker has closed and the focus is back where it was. With anything else the picker closes.

@racket[enabled?] may give an @racket[off-because] for an item that can't be chosen now. The item then comes after all others, dimmed, with the reason in place of its @racket[detail]. Choosing it asks what to do
instead, with the step that the reason offers, if any. An item for which it gives @racket[#f] is left out, unless @racket[rank] is @racket[#f].

@racket[row-actions] gives what else can be done with a row: a button each, under the list, for the highlighted one, and their shortcuts. A shortcut
that the field has a use for, such as Copy's, is the action's here. The picker closes before the action runs.

@racket[rank] is given what is typed and an item, and answers how well they go together: a number, higher first, or @racket[#f] to leave the item
out. Those that go equally well keep their order. It is asked for every item at each key, so it should be quick. For items that are searched
elsewhere, by a server for one, @racket[on-type] hears each text, and with @racket[#f] for @racket[rank] the items are shown as they are.}
@defproc[(picker-step? [v any/c]) boolean?]{}
@defproc[(text-rank [typed string?] [text string?]) (or/c #f real?)]{The usual order. Each word typed has to be in the text, in either case. Texts that
start with what is typed come first, then those with a word that starts with each word typed.}

@section{Showing things}
@declare-exporting[rally-kit/main]

@constructor-entry[(rally-kit/badge badge) ([content (or/c string? exact-nonnegative-integer? signal?)])
                   element?]{A count or a word on a small round ground. A count above @racket[#:most] is shown as that number and a
plus sign. In a button its text is part of the button's name, so a screen reader says ``Inbox 3''.}

@constructor-entry[(rally-kit/card card) ([child (or/c #f element?)] ...)
                   element?]{A column on a ground of its own. With an @racket[#:action] all of it is one button: one stop for Tab, with
a button's looks under the pointer, pressed and focused. Such a card only shows what is in it, so put no control in one. It is
named by its texts, or by @racket[#:name]. A wall of cards is a @racket[wrap-row] of them.}

@constructor-entry[(rally-kit/avatar avatar) ([name string?])
                   element?]{A person's picture in a circle, or their @racket[initials] when there is none. A picture that is not square
is cut to its middle. A screen reader says the name.}
@defproc[(initials [name string?]) string?]{The first letter of the first word and of the last, in upper case.}

@constructor-entry[(rally-kit/empty-state empty-state) ([title string?])
                   element?]{What stands where a list would be when there is nothing in it: an icon, the title, a longer
@racket[#:message] and a button for an @racket[#:action], in the middle of the room it has.}
@defproc[(list-or-empty [xs (or/c items? signal?)] [full element?] [empty element?]) element?]{Shows @racket[empty] while
there is nothing in @racket[xs], and @racket[full] otherwise. @racket[xs] is any items, such as @racket[mutable-items], or a
signal of them.}

@constructor-entry[(rally-kit/quick-peek quick-peek) ([view element?])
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
@declare-exporting[rally-kit/main]

@constructor-entry[(rally-kit/segmented segmented) ([choices list?])
                   element?]{One of a few choices, all of them shown side by side. It is a radio group: one stop for Tab, at the
chosen one, where the arrows choose. The choices are any values, as
those of a @racket[radio-group], with the same @racket[#:label], @racket[#:selected] and @racket[#:on-change].

@racketblock[
(segmented '("Day" "Week" "Month") #:name "Show" #:selected shown
           #:on-change (lambda (s) (signal-set! shown s)))]}

@constructor-entry[(rally-kit/check-list check-list) ([items (or/c list? items? signal?)])
                   element?]{Items of which any number are checked, in one stop for Tab: the arrows move, and Space, Return or a
click checks and unchecks. @racket[#:checked] is an immutable set of the items checked, or a signal of one, and
@racket[#:label] gives an item's words.}

@constructor-entry[(rally-kit/property-list property-list) ([entries (listof (or/c property-row? property-group?))])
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

@constructor-entry[(rally-kit/color-picker color-picker) () element?]{Swatches, a slider for each of red, green and
blue, and the hexadecimal value, all of one colour. @racket[#:value] is a colour or a signal of one, and @racket[#:on-change]
gets @racket["#RRGGBB"]. @racket[#:colors] gives other swatches, each a name and a colour.}

@constructor-entry[(rally-kit/theme-picker theme-picker) () element?]{A small picture of each theme, light and dark, with its
name. @racket[#:value] is the id of a @racket[theme-family], or a signal of one, and @racket[#:on-change] gets the id chosen. @racket[#:families] is
what there is to choose from, @racket[theme-families] unless it is given. A program that lets a person choose keeps the id, and reads it where its window's theme is made, so that open
windows change at once:
@racketblock[
(define chosen (setting 'theme 'rally))
(theme-picker #:value chosen #:on-change (lambda (id) (signal-set! chosen id)))
(open-window view
             #:follow-appearance
             (lambda (look)
               (system-theme look #:family (or (find-theme-family (signal-ref chosen)) rally-family))))]}

@constructor-entry[(rally-kit/key-profile-picker key-profile-picker) () element?]{The sets of shortcuts to choose from, a radio button each: those of the system and
those of Emacs. @racket[#:value] is the id of a @racket[key-profile], or a signal of one, and @racket[#:on-change] gets the id chosen. A program with profiles of its own
gives them all as @racket[#:profiles]. A program keeps the id, and has its key profile follow it:
@racketblock[
(define chosen (setting 'keys 'system))
(set-key-profile! (signal-map (lambda (id) (or (find-key-profile id) system-key-profile)) chosen))
(key-profile-picker #:value chosen #:on-change (lambda (id) (signal-set! chosen id)))]}

@constructor-entry[(rally-kit/calendar date-picker) () element?]{A button that shows a date, and opens a
@racket[calendar] to choose another. @racket[#:value] is a @racket[date], @racket[#f] for none yet, or a signal of either, and
@racket[#:on-change] gets the date chosen.}
@constructor-entry[(rally-kit/calendar calendar) () element?]{A month of days, with buttons for the month before and the one
after. The arrows go by day and by week, Page Up and Page Down by month, Home and End to the ends of the week, and Return or a
click chooses. The week starts where the person's settings say, and a screen reader says each day as a whole date.}

@constructor-entry[(rally-kit/font-picker font-picker) () element?]{The families this program can draw, found by typing, and a
sample of the one chosen. @racket[#:value] is a family name, a @racket[font], or a signal of one of these. With a font its size, weight and
slant are chosen too. @racket[#:on-change] gets a name when the value is one, and otherwise a font (rally #588). A family that lacks the weight or slant asked for
is drawn in the nearest it has.}

@constructor-entry[(rally-kit/time-picker time-picker) () element?]{The hour and the minute, as the person's locale writes a
time: hours from 0 to 23, or from 1 to 12 with a choice of AM and PM in the locale's words. @racket[#:value] is a @racket[date], @racket[#f] for none yet, or a signal of either, and @racket[#:on-change] gets the
date with that hour and minute.}
@defproc[(day [year exact-integer?] [month (integer-in 1 12)] [day (integer-in 1 31)]) date?]{A date, as the two take and give
them. Of a @racket[date] made in another way only the year, the month and the day count.}

@constructor-entry[(rally-kit/shortcut-recorder shortcut-recorder) () element?]{A button that takes the next keys
pressed as a shortcut. @racket[#:value] is a key spec, as @racket[#:keys] takes, or @racket[#f], and @racket[#:on-change] gets
the new one. Escape leaves what there was, and Tab goes on.}

@section{Numbers}
@declare-exporting[rally-kit/main]

@constructor-entry[(rally-kit/chart chart) ([data (or/c (listof (cons/c string? real?)) signal?)])
                   element?]{Bars, or a line with @racket[#:kind] @racket['line], of values that each have a label, with their
axis. The pointer picks out the value under it, and a screen reader says them all.}
@constructor-entry[(rally-kit/chart sparkline) ([numbers (or/c (listof real?) signal?)])
                   element?]{A small line of numbers, to stand in a text or a table.}
@constructor-entry[(rally-kit/chart progress-ring) ([value (or/c #f (real-in 0 1) signal?)])
                   element?]{How far work has come, as a ring; @racket[#f] while that is not known.}

@section{While something loads}
@declare-exporting[rally-kit/main]

@deftogether[(@constructor-entry[(rally-kit/loading loading-lines) ([n exact-positive-integer?]) element?]
              @constructor-entry[(rally-kit/loading loading-rows) ([n exact-positive-integer?]) element?])]{The outline of
what is to come: lines of text, or rows of a list with a circle at the start. A light goes over it, but not in a theme for
reduced motion. A screen reader hears its @racket[#:name], or that something is loading, and nothing of the shapes.

@racketblock[
(task-view folder read-letters
           #:pending (lambda () (loading-rows 5))
           #:done letters-list
           #:failed (lambda (e) (text (exn-message e))))]}
@constructor-entry[(rally-kit/loading loading-shape) () element?]{One such shape, to make other outlines of. It is 12
pixels high and as wide as there is room, unless @racket[#:height] and @racket[#:width] say otherwise.}

@section{Messages and places}
@declare-exporting[rally-kit/main]

@constructor-entry[(rally-kit/info-bar info-bar) ([message (or/c string? signal?)])
                   element?]{A message about what a page shows, which stays until it is dealt with. It comes and goes with
@racket[#:visible?], as any element does, and never takes the focus. A screen reader says it when it comes or changes: an
error at once, the others when it has finished what it is saying. With @racket[#:on-dismiss] it has a button to close it,
where the application makes it go; @racket[#:action] gives it another button.}

@constructor-entry[(rally-kit/notice-area notice-area) ([current (or/c #f notice? signal?)] [page element?])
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
@deftogether[(@defproc[(notice [text string?] [#:kind kind (or/c 'info 'success 'warning 'error) 'info] [#:undo undo (or/c #f (-> any)) #f] [#:time time (or/c #f (>/c 0)) 8000]) notice?]
              @defproc[(notice? [v any/c]) boolean?])]{What a @racket[notice-area] shows. With @racket[undo] it has an Undo button,
which closes the notice and calls it. @racket[time] is how long it stays, in milliseconds; with @racket[#f] it stays until it is closed.
@racket[kind] is its picture and colour; a screen reader says an @racket['error] at once, as an alert, and the others when it has said what it is saying.}

@constructor-entry[(rally-kit/breadcrumb breadcrumb) ([places (or/c list? signal?)])
                   element?]{The way to the place that is shown, from the outermost. Each place is a button that calls
@racket[#:on-go] with it, but for the last, which is where the person is. @racket[#:label] gives a place's words. Of more than
@racket[#:most] places, or more than there is width for, the first and the last ones show, and the others are in a menu
between them.}

@include-section["console.scrbl"]
@include-section["programs.scrbl"]
@include-section["looking.scrbl"]

@section{Pages}
@declare-exporting[rally-kit/main]

@constructor-entry[(rally-kit/nav-sidebar nav-sidebar) ([pages (listof tab?)])
                   element?]{The sections of a window in a list at one side, and the chosen one's page beside it, with a divider
that can be moved. The pages are @racket[tab]s, as for @racket[tabs]. A page is made the first time it is shown and then kept.
@racket[#:selection] is the index of the one shown, and @racket[#:sidebar-width] how wide the list is at first.

@racketblock[
(nav-sidebar (list (tab "General" (lambda () (general-page)) #:icon 'settings)
                   (tab "Accounts" (lambda () (accounts-page)))))]}

@constructor-entry[(rally-kit/pager pager) ([pages (listof (or/c element? (-> element?)))])
                   element?]{Pages shown one at a time, with a button back, one forward and a dot for each. The dots are a radio
group, and Page Up and Page Down turn the page too. A screen reader hears which page of how many.}

@constructor-entry[(rally-kit/wizard wizard) ([steps (listof wizard-step?)])
                   element?]{A task done one step at a time. Next waits until the step shown is complete, and on the last step it is
Finish, which calls @racket[#:on-finish]. With @racket[#:on-cancel] there is a Cancel button. Steps are kept, so Back finds what
was entered, and Back and Next put the focus in the step they show. @racket[#:selection] is the index of the step shown.}
@deftogether[(@defproc[(wizard-step [title string?] [make (-> element?)] [#:complete? complete? (or/c boolean? signal?) #t]) wizard-step?]
              @defproc[(wizard-step? [v any/c]) boolean?])]{One step of a @racket[wizard]: its title, what makes its page, and
whether what it asks for has been given.}

@section{History}
@declare-exporting[rally-kit/main]

The changes that led to what is shown. Each control is given an @racket[editor-state], or for data that is no text a pair of a
@racket[history?] and the current value, or a signal of either.

@constructor-entry[(rally-kit/history-list history-list) ([current (or/c editor-state? (cons/c history? any/c) signal?)])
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
@constructor-entry[(rally-kit/history-list undo-step-button) ([current (or/c editor-state? (cons/c history? any/c) signal?)]
                                                                    [step (or/c #f exact-nonnegative-integer? signal?)])
                   element?]{The list's button by itself, for one step, as beside a message in which a program says what it did. It
counts the changes that would go, and is not enabled once the step is undone.}
@defproc[(history-marks [current (or/c editor-state? signal?)] [step (or/c #f exact-nonnegative-integer? signal?)]) signal?]{An
@racket[#:overlay] for a @racket[text-view] that marks what undoing the step, with those that build on it, would take away or
change; a line stands where it would only put text back.}
@defproc[(mark-places [places (listof (cons/c exact-nonnegative-integer? exact-nonnegative-integer?))]) (-> gfx? procedure? any)]{An
@racket[#:overlay] that marks these places, as @racket[change-places] gives them.}

@section{The kit's words}
@declare-exporting[rally-kit/main]

@defparam[current-kit-words words kit-words/c]{The words to say in place of the English ones, as @racket[current-words] is for
Rally's. A word it leaves out is said in English. Set it before the first window opens.}
@defthing[english-kit-words kit-words/c]{All of the kit's words, each by its name.}
@defthing[kit-words/c flat-contract?]{An immutable hash from names in @racket[english-kit-words] to strings. A text has @tt{~a} where
the English one has, as often.}
@defproc[(kit-word [name symbol?] [what string?] ...) string?]{The word with this name, in the words that are current. Where its
text has @tt{~a}, each @racket[what] goes in, in order.}
