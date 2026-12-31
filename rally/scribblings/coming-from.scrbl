#lang scribble/manual
@; For a person, or a model, with a program on racket/gui (rally #354). The program after its move is
@; rally-demo/moved/expenses.rkt, read from the file. The one before is here only: nothing in the repository requires racket/gui.
@(require "program.rkt"
          (for-label racket/base racket/contract/base racket/list racket/string racket/match racket/system compiler/find-exe
                     rally rally/grid rally/dock rally/documents rally/print rally/forms rally/transfer rally/system rally/owners rally/editor rally/draw rally/element rally/test rally/description))
@(define (gui . names) (apply tt names))

@title[#:tag "moving-from-racket-gui"]{Moving a program from racket/gui}

This section moves one program, says what each class of @tt{racket/gui} becomes, lists what Rally has nothing for yet, and says how a
program can use both meanwhile. @secref["coming-from"] has a shorter table with the operators of @tt{gui-easy}, whose programs
have less to change: an observable becomes a @tech{signal}, and a view stays a function that returns one.

@section{One program, before and after}

Expenses has a form, a list, a total and a menu that saves a file. With @tt{racket/gui}:

@codeblock[#:keep-lang-line? #t]|{
#lang racket/base
(require racket/gui/base racket/class racket/format racket/list)

(struct expense (what amount))
(define expenses '())
(define (amount-text n) (~r n #:precision '(= 2)))

(define frame (new frame% [label "Expenses"] [width 420] [height 420]))
(define fields (new horizontal-panel% [parent frame] [stretchable-height #f]))
(define what (new text-field% [parent fields] [label "For"]))
(define amount (new text-field% [parent fields] [label "Amount"]))
(new button% [parent fields] [label "Add"]
     [callback (lambda (button event) (add!))])
(define rows
  (new list-box% [parent frame] [label #f] [choices '()]
       [columns '("For" "Amount")] [style '(single column-headers)]
       [callback (lambda (box event) (update-delete!))]))
(define total (new message% [parent frame] [label ""] [auto-resize #t]))
(define delete
  (new button% [parent frame] [label "Delete"]
       [callback (lambda (button event) (delete!))]))

;; Shows the list as it is now. Every change has to call it.
(define (show!)
  (send rows set
        (map expense-what expenses)
        (map (lambda (e) (amount-text (expense-amount e))) expenses))
  (send total set-label
        (format "Total ~a" (amount-text (apply + (map expense-amount expenses)))))
  (update-delete!))
(define (update-delete!)
  (send delete enable (and (send rows get-selection) #t)))

(define (add!)
  (define n (string->number (send amount get-value)))
  (cond
    [(and (real? n) (positive? n))
     (set! expenses (append expenses (list (expense (send what get-value) n))))
     (send what set-value "")
     (send amount set-value "")
     (show!)]
    [else (message-box "Expenses" "The amount is not a number above 0." frame '(ok stop))]))
(define (delete!)
  (define-values (before after) (split-at expenses (send rows get-selection)))
  (set! expenses (append before (rest after)))
  (show!))
(define (save!)
  (define path (put-file "Save the expenses" frame #f "expenses.txt"))
  (when path
    (call-with-output-file path #:exists 'truncate
      (lambda (out)
        (for ([e (in-list expenses)])
          (fprintf out "~a\t~a\n" (expense-what e) (amount-text (expense-amount e))))))))

(define bar (new menu-bar% [parent frame]))
(define file-menu (new menu% [parent bar] [label "&File"]))
(new menu-item% [parent file-menu] [label "&Save As..."] [shortcut #\s]
     [callback (lambda (item event) (save!))])

(show!)
(send frame show #t)
}|

With Rally:

@program["../moved/expenses.rkt"]

@section{The order to work in}

@itemlist[#:style 'ordered
@item{@bold{Find the state.} Each variable that a callback changes with @racket[set!], and each value that is kept only in a
widget and read with @tt{(send field get-value)}, becomes a @racket[signal]. In Expenses these are the list, what is
typed in the two fields, and the row that is chosen.}
@item{@bold{Turn what follows from it into @racket[signal-map].} The total, the rows, and whether Delete is enabled are computed from
the state. @tt{show!} and @tt{update-delete!}, and every call of them, go.}
@item{@bold{Make each command an @racket[action].} It has the title, the shortcut, when it is enabled and what it does. The button and
the menu take the same one.}
@item{@bold{Build the tree from the inside out.} @tt{racket/gui} makes the frame first and gives it to each child as
@tt{parent}. In Rally the children are arguments of their container, and @racket[open-window] comes last.}
@item{@bold{Give every control an @racket[#:on-change] that sets its signal.} A control never changes its own value: without
this it seems dead.}
@item{@bold{Take apart what waits for a dialog.} @racket[choose-file] and @racket[ask-choice] return at once. What came
after the dialog goes into the function they are given.}
@item{@bold{Start it.} Open the window in @racket[(call-now (lambda () ...))] and end the main program with
@racket[(wait-for-windows)]. After that only the @tech{interface thread} may touch elements and signals. Other threads use
@racket[signal-post!] or @racket[call-soon].}]

@section{What each class becomes}

@(define (table . rows)
   (tabular #:sep @hspace[2] #:row-properties '(bottom-border ()) #:style 'boxed
            (cons (list @bold{racket/gui} @bold{Rally}) rows)))

@bold{Windows and containers}

@table[
(list @gui{frame%} @elem{@racket[open-window]; its @racket[#:on-close] and @racket[#:can-close?] are @tt{on-close} and @tt{can-close?}})
(list @gui{dialog%} @elem{@racket[open-window] with @racket[#:owner] and @racket[#:modal?], or @racket[dialog] inside the window})
(list @gui{vertical-panel%, horizontal-panel%} @elem{@racket[column], @racket[row]; also @racket[grid], @racket[wrap-row], @racket[stack]})
(list @elem{@tt{panel:horizontal-dragable%}, of @tt{framework}} @racket[split-pane])
(list @gui{tab-panel%} @racket[tabs])
(list @gui{group-box-panel%} @elem{a @racket[column] whose first child is a @racket[text]})
(list @elem{a panel with @tt{'vscroll}} @racket[scroll-area])
(list @gui{change-children, delete-child} @elem{@racket[signal-view], @racket[keyed-view], or @racket[#:visible?]})]

@bold{Controls}

@table[
(list @gui{message%} @elem{@racket[text], or @racket[image] for a picture})
(list @gui{button%} @elem{@racket[button], or @racket[icon-button]})
(list @gui{check-box%} @elem{@racket[checkbox], or @racket[switch]})
(list @gui{radio-box%} @racket[radio-group])
(list @gui{choice%} @racket[choice])
(list @gui{combo-field%} @racket[combo-box])
(list @gui{list-box%} @elem{@racket[list-view] over a @racket[list-source]; with editable cells, @racket[data-grid]})
(list @elem{@tt{hierarchical-list%}} @elem{@racket[tree] over a @racket[tree-source]})
(list @gui{slider%, gauge%} @elem{@racket[slider], @racket[progress]})
(list @gui{text-field%} @elem{@racket[text-field]; with @tt{'multiple}, @racket[text-area]; with @tt{'password}, @racket[#:obscured?]; for a number,
@racket[number-field]})
(list @gui{canvas%} @elem{@racket[canvas], which draws with @racketmodname[rally/draw]; one with parts or a state of its own, @racket[define-element]})
(list @elem{@tt{text%} in an @tt{editor-canvas%}} @elem{@racket[text-view], with styles and pictures as @tech{decorations}})]

@bold{Menus, dialogs and the rest}

@table[
(list @gui{menu-bar%, menu%} @elem{@racket[menu-bar] of @racket[bar-menu]s, shown by @racket[set-menu-bar!]})
(list @gui{menu-item%} @racket[action])
(list @gui{checkable-menu-item%} @elem{@racket[action] with @racket[#:checked?]})
(list @gui{separator-menu-item%} @racket[menu-separator])
(list @gui{popup-menu%} @elem{the @racket[#:context-menu] of any element})
(list @gui{append-editor-operation-menu-items} @racket[edit-entries])
(list @gui{get-file, put-file, get-directory} @elem{@racket[choose-file] with @racket['open], @racket['save] or @racket['folder]})
(list @gui{message-box} @racket[ask-choice])
(list @gui{the-clipboard} @elem{@racket[request-clipboard-text], @racket[set-clipboard-text!]})
(list @gui{on-drop-file} @elem{the @racket[#:drop] of any element, a @racket[drop-target]})
(list @gui{timer%} @racket[call-after])
(list @gui{queue-callback} @elem{@racket[call-soon]; to change one signal, @racket[signal-post!]})
(list @gui{yield} @elem{@racket[wait-for-windows] at the end of a program; for a dialog's answer, @racket[wait-for-answer]})
(list @gui{get-display-size} @racket[screens])
(list @gui{get-text-from-user, get-choices-from-user} @elem{a @racket[dialog] with a field or a list in it})
(list @gui{get-color-from-user, get-font-from-user} @elem{@tt{color-picker} and @tt{font-picker} of @tt{rally-kit}, in a @racket[dialog];
the second gives a family, and with a font for its value the size, weight and slant too})
(list @gui{get-page-setup-from-user} @racket[page-setup-dialog])
(list @gui{printer-dc%} @elem{@racket[paginate] of a tree or @racket[paginate-text] of a document gives pages; @racket[print-pages!] shows the system's print dialog})
(list @elem{@tt{pdf-dc%}, of @tt{racket/draw}} @elem{@racket[write-pdf], of the same pages})]

@bold{Properties}

@table[
(list @gui{[stretchable-width #t]} @elem{@racket[#:grow]})
(list @gui{[spacing 8] [border 12]} @elem{@racket[#:gap] and @racket[#:padding]})
(list @gui{[alignment '(center center)]} @elem{@racket[#:align]})
(list @gui{[min-width 100]} @elem{@racket[#:min-width]})
(list @gui{(send x enable on?)} @elem{@racket[#:enabled?] with a signal})
(list @gui{(send x show on?)} @elem{@racket[#:visible?] with a signal})
(list @gui{(send x set-label s)} @elem{a signal as the content})
(list @gui{(send x focus)} @racket[focus!])
(list @gui{on-char, on-event} @elem{@racket[#:keys], and the @racket[#:on-key] and @racket[#:on-pointer] of a @racket[canvas]})]

@section{What has no equivalent yet}

@itemlist[
@item{@tt{pasteboard%}, and @tt{snip%}s that a person moves about. A picture or a view inside text is a decoration.}
@item{@tt{gl-context<%>}: OpenGL in a canvas.}
@item{@tt{play-sound}.}
@item{The system's own widgets. Rally draws all of its controls, so none looks exactly like the system's.}]

Rally also has what @tt{racket/gui} lacks: an icon in the system's tray (@racket[set-tray!]) and notifications (@racket[notify!]).

@section{Using both meanwhile}

A program cannot open Rally's windows and those of @tt{racket/gui} in one process. The other library may be there without the
program asking for it: a package that requires @tt{racket/gui/base} loads it, and DrRacket is itself a @tt{racket/gui} program,
so run a Rally program with @exec{racket}.

@tabular[#:sep @hspace[2] #:row-properties '(bottom-border ()) #:style 'boxed
(list (list @bold{System} @bold{What happens when racket/gui is loaded first})
      (list "macOS" @elem{Rally's first window raises @tt{the Cocoa host cannot run in a process that has loaded racket/gui; run one of the
two as a program of its own}.})
      (list "Windows" @elem{The same, with @tt{the Win32 host}.})
      (list "Linux" @elem{The same, with @tt{the GTK host}. @tt{racket/gui} loads GTK 3 and Rally GTK 4, which cannot share a process.}))]

Nothing notices it on any system when @tt{racket/gui} is loaded after Rally's first window. On Linux, GTK may then end the process. What this table says is read from the
code of Rally, and was not tried on each system.

What works is a second process. Move one window at a time, and run what is not moved yet as a program of its own. The two talk
through standard input and output. A place does not do: it is in the same process.

@program["../moved/old-window.rkt"]

The old program writes its answer with @racket[displayln], followed by @racket[(flush-output)], since output to another program is
held back until then.
