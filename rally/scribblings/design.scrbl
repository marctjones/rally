#lang scribble/manual
@; What a designer of windows calls (rally #657, a trial). Included by rally.scrbl.
@(require "constructor-entry.rkt" scribble/example (for-label racket/base racket/contract/base rally rally/records rally/transfer rally/element rally/dev rally/design rally/test))
@(define ev (make-base-eval))
@(ev '(require rally rally/design rally/test (only-in rally/element element-key) racket/list))

@title[#:tag "module-rally-design"]{A designer of windows: @racketidfont{rally/design}}
@defmodule[rally/design]
This is a trial. Everything here may still change, or go.

What a program needs that lets a person put a window together by hand: every control as data, and a view of a design in which a click chooses a control and does not work it. The designer
itself, with its list to drag from, its sheet of properties and its files, is an application and not in Rally. The gallery's page ``Design a window'' is a small one.

The design is best an ordinary Racket file. @racket[live-require] loads it, so each control knows the call that made it; the designer changes the text there, saves, and calls
@racket[rally-reload!]. What a person writes in the file by hand then shows as well.

@bold{Showing a design runs its code}, in the designer's own process. Show only files that the person would run.

@section[#:tag "controls-as-data"]{Every control as data}
@margin-note{Everything here may still change.}

@defproc[(controls) (listof control?)]{The controls that a designer can place, in the order of a list to choose from. Dialogs, popups and menus are not among them, nor what only code can make.}
@defproc[(control-of [v (or/c element? symbol?)]) (or/c #f control?)]{The control that an element is, or that has the name.}
@deftogether[(@defproc[(control? [v any/c]) boolean?]
              @defproc[(control-name [c control?]) symbol?]
              @defproc[(control-module [c control?]) symbol?]
              @defproc[(control-group [c control?]) (or/c 'layout 'text 'press 'choose 'data 'show)]
              @defproc[(control-children [c control?]) (or/c 0 1 2 +inf.0)]
              @defproc[(control-sample [c control?]) string?]
              @defproc[(control-constructor [c control?]) procedure?])]{The module gives the constructor. @racket[control-children] is how many controls may be put in it, and @racket[control-sample] is
the shortest code that makes one that can be used, for a module that requires @racketmodname[rally] and the control's own.}
@defproc[(control-properties [c control?]) (listof control-property?)]{What the constructor takes by keyword: the events first, then what is the control's own, its look, and what every element has.}
@deftogether[(@defproc[(control-property? [v any/c]) boolean?]
              @defproc[(control-property-name [p control-property?]) symbol?]
              @defproc[(control-property-group [p control-property?]) (or/c 'event 'own 'look 'common)]
              @defproc[(control-property-takes [p control-property?]) any/c]
              @defproc[(control-property-kind [p control-property?]) (or/c #f value-kind?)]
              @defproc[(control-property-default [p control-property?]) any/c]
              @defproc[(control-property-required? [p control-property?]) boolean?]
              @defproc[(control-property-accepts? [p control-property?] [v any/c]) boolean?])]{@racket[control-property-takes] is the contract as it is written, to show. @racket[control-property-kind] is
the kind of value for a form (@secref["records"]), or @racket[#f] where only code says the value. A property that may be @racket[#f] has it when the code does not give it.}

@examples[#:eval ev
(define b (control-of 'button))
(control-sample b)
(for/list ([p (control-properties b)] #:when (eq? (control-property-group p) 'event)) (control-property-name p))
(control-property-takes (findf (lambda (p) (eq? (control-property-name p) 'direction)) (control-properties b)))]

@section[#:tag "design-view"]{A design that is chosen from}
@margin-note{Everything here may still change.}

@constructor-entry[(rally/private/controls/design-view design-view) ([design element?]) design-view?]{Shows @racket[design] as it looks in a program. It gets no press, key or drag, and
nothing in it takes the focus.

A @deftech{part} of a design is what one call made: unless @racket[#:part-of] says otherwise, the @racket[srcloc] of that call (@racket[element-part]). All that a button is made of is one part, and
so are all the controls that one call in a loop makes. @racket[#:part-of] takes an element and gives its part, any value, or @racket[#f] for an element that belongs to what it is in.

A click or the arrow keys choose a part: @racket[#:selected] is the one chosen, or @racket[#f], and @racket[#:on-select] hears each change. Up and Down go through all of them, Left goes out to the
container and Right into it. @racket[#:on-open] hears of a double click and of Return. Other keys are free for the program's @racket[#:keys], such as Delete.

@racket[#:on-drop] gets a value that was dropped and the @racket[design-place] it was dropped at. @racket[#:takes?] says of a value whether it may be; a value is what the drag's
@racket[drag-data] was given. With @racket[#:on-drop], a person can drag a part too, which comes as a @racket[design-part]. It is never offered a place inside itself, or the one it has.

Places in a file change with its text, so give the part to be chosen again after a change.}
@defproc[(design-view? [v any/c]) boolean?]{}
@defproc[(element-part [el element?]) (or/c #f srcloc?)]{The call that made the element: the first of @racket[element-sources].}
@defstruct*[design-part ([part any/c]) #:transparent]{A part of the design that is dragged.}
@defstruct*[design-place ([in any/c] [before any/c]) #:transparent]{Where a drop goes: in the part @racket[in], or @racket[#f] when nothing is in the design yet, and before the part @racket[before], or
@racket[#f] for the end.}

@examples[#:eval ev #:label "With keys for parts, as there is no file here:"
(define heard '())
(define design
  (design-view (column (text "Name" #:key 'label) (button "OK" #:key 'ok #:action (lambda () (error "never"))))
               #:part-of element-key #:on-select (lambda (part) (set! heard (cons part heard)))))
(define design-window (make-headless design #:width 200 #:height 80 #:theme light-theme))
(code:comment "a click on the button")
(void (headless-click! design-window 20 30))
heard]
