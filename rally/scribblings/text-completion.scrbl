#lang scribble/manual
@; Included by rally.scrbl after "Where a position is on screen"
@(require (for-label racket/base racket/contract/base rally rally/grid rally/dock rally/documents rally/print rally/forms rally/transfer rally/system rally/owners rally/editor rally/draw rally/element rally/test))

@title[#:tag "text-completion"]{A list of choices at the caret}
@declare-exporting[rally/editor]
@margin-note{Everything here may still change before the first stable release.}

A @racket[text-view] given @racket[#:completions] offers what could be typed, in a list at the caret, while the person
goes on typing:
@racketblock[
(text-view (text-document "price total\npr") #:completions word-completions)]

@racket[#:completions] is a procedure of the document and the caret's position. It answers with a @racket[completions],
or with @racket[#f] when it has nothing to offer. The view asks it after each letter or digit that is typed, after a
deletion while the list is open, and when the command @racket['complete] runs, which a keymap may bind to a key. It is
not asked while an input method composes, nor with a selection.

The procedure runs on a thread of its own, so it may take its time: read a file, or ask another process. When the
person types on, or the caret moves, the question that is out is cancelled, as @racket[task-view] cancels its work, and
its answer never shows. In a long text it is still asked after each letter, so one that copies the whole text, as
@racket[editor-state-string] does, allocates that much for each letter: read the part that is needed, with @racket[rope-ref-string]. Since it runs beside the interface it must not touch the view; the document it is given is an
immutable value.

While the list is open the keyboard focus and the input method stay with the text. Up, Down, Page Up and Page Down move
in the list, Return and Tab put the chosen entry into the text, and Escape closes the list; every other key is the
text's, and typing on asks again. Until the new answer is there the list is the one from before: Return and Tab then accept
an entry only when its text, or for one with a procedure its label, goes on from what is typed, and otherwise do what they do with no list. A click on an entry accepts it. Moving the caret, an edit by the program and losing the
focus close the list. Accepting replaces the text from the completions' @racket[_from] to the caret in one edit, which
Undo takes back in one step. A screen reader is told that the list is open and follows the chosen entry.

@defproc[(completions [from exact-nonnegative-integer?] [choices (listof (or/c string? completion?))]) completions?]{What could be typed:
the text from @racket[from] to the caret is what a choice replaces, and the list opens below @racket[from]. A choice is
a string, or a @racket[completion] where the list should show something other than what goes into the text.}
@defproc[(completion [label string?] [text (or/c string? (-> text-view? exact-nonnegative-integer? exact-nonnegative-integer? any))]) completion?]{A choice
that the list shows as @racket[label] and that puts @racket[text] into the text.

With a procedure for @racket[text] the choice puts nothing in. The list closes, and the procedure is called on the interface thread with the view and
the two ends of what was typed: the completions' @racket[_from] and the caret (rally #625). It changes the text itself, at once or later, or does something else. Undo takes
back what it did and nothing more. Use it for a choice that asks a question first, or that puts in more than plain text:
@racketblock[
(completion ";sig" (lambda (view from to)
                     (text-view-dispatch!
                      view
                      (make-transaction (text-view-document view) #:changes (list (list from to "Yours sincerely,"))))))]}
@deftogether[(@defproc[(completions? [v any/c]) boolean?]
              @defproc[(completions-from [c completions?]) exact-nonnegative-integer?]
              @defproc[(completions-choices [c completions?]) (listof (or/c string? completion?))]
              @defproc[(completion? [v any/c]) boolean?]
              @defproc[(completion-label [c completion?]) string?]
              @defproc[(completion-text [c completion?]) (or/c string? procedure?)])]{Whether a value is one of these, and what it was made from.}
@defproc[(word-completions [document editor-state?] [position exact-nonnegative-integer?]
                           [#:least least exact-positive-integer? 2] [#:most most exact-positive-integer? 50])
         (or/c #f completions?)]{The words of the document's own text that go on from the word that ends at
@racket[position], in alphabetical order and at most @racket[most] of them. @racket[#f] when that word has fewer than
@racket[least] characters, when the position is inside a word, and when no word goes on from it.}
@deftogether[(@defproc[(text-view-completions [view text-view?]) (or/c #f completions?)]
              @defproc[(text-view-completion-list [view text-view?]) (or/c #f element?)])]{The completions whose list is
open now, and that list, a @racket[list-view]; @racket[#f] while none is open.}
