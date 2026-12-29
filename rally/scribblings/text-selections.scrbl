#lang scribble/manual
@; Included by rally.scrbl after "A list of choices at the caret"
@(require (for-label racket/base racket/contract/base rally rally/grid rally/dock rally/documents rally/print rally/forms rally/transfer rally/system rally/owners rally/editor rally/draw rally/element rally/test))

@title[#:tag "text-selections"]{Several selections at once}
@declare-exporting[rally/editor]
@margin-note{Everything here may still change before the first stable release.}

A @racket[text-view] can have several carets and selections. What is typed goes in at each of them, and so do
deleting, new lines and the movements; Shift with a movement extends each. An edit at several places is one transaction,
so Undo takes it back in one step and brings back every selection.

@itemlist[
 @item{Alt with a click, Option on a Mac, adds a caret, and takes away the one it is on. With a drag, or a double or
       triple click, it adds a selection.}
 @item{Alt and Shift with a drag select a rectangle, from the caret to the pointer: a selection in each row, or a caret
       where the rectangle has no width. Rows too short to reach into it are left out.}
 @item{Alt, Mod and Up or Down add a caret in the row above the first one, or below the last one. Mod is Command on a Mac and
       Control elsewhere.}
 @item{Escape leaves the main selection alone. With no other there, the key is not the text's.}]

Copy puts a line on the clipboard for each selection that is not empty. Pasting as many lines as there are carets gives
each caret a line; any other text goes in whole at each.

One range is the main one: the last that was added. It is what @racket[text-view-selection],
@racket[text-view-state-anchor] and @racket[text-view-state-caret] give, what @racket[_on-selection] tells, what is
scrolled into sight, and where an input method composes; what it commits goes in at every caret. A screen reader reads
the main selection, and is told how many there are when that changes. The list of completions opens only when there is one caret.
Selected text can be dragged elsewhere only when there is one selection.

Two more commands have no key of their own, since applications use the usual ones for other things. A program editor binds them:
@racketblock[
(text-view document
           #:keymap (hash-set* (default-text-keymap)
                               '(meta #\d) 'select-next-match
                               '(meta shift #\l) 'select-all-matches))]
The command @racket['select-next-match] selects the word at the caret, and from then on adds the next place with the
same text. The command @racket['select-all-matches] selects all of them at once. Upper and lower case count.

@defproc[(text-view-set-selection! [view text-view?] [selection selection?]) any]{Selects every range of
@racket[selection] (@racket[make-selection]) and shows the main one's caret. What is selected now is
@racket[(text-view-state-selection (text-view-state-of view))].}
@defproc[(at-each-caret [move (-> view-context? text-view-state?)]) (-> view-context? text-view-state?)]{The command
that moves every caret as @racket[move], a command that moves one, says. A command made with @racket[view-move] alone
leaves one range.
@racketblock[
(define two-right
  (at-each-caret
   (lambda (c)
     (define s (view-context-state c))
     (view-move s (min (+ 2 (text-view-state-caret s)) (editor-state-length (view-context-document c)))
                #:extend? (view-context-extend? c)))))]}
@defproc[(view-ranges [state text-view-state?] [ranges (listof sel-range?)] [main exact-nonnegative-integer?]
                      [affinity affinity/c 'before]
                      [others (hash/c exact-nonnegative-integer? (cons/c affinity/c (or/c #f real?))) (hasheqv)])
         text-view-state?]{The state with these ranges selected, the one at the index @racket[main] the main one. The last
two arguments are the state's @racket[_affinity] and @racket[_others].}
@defproc[(view-paste [c view-context?] [text (or/c string? styled-text?)]) transaction?]{The edit that pastes @racket[text]: a line at each
caret when there are as many, else all of it at each.}
