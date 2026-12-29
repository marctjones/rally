#lang scribble/manual
@; Included by rally.scrbl after "Texts of many lines"
@(require (for-label racket/base racket/contract/base rally rally/grid rally/dock rally/documents rally/print rally/forms rally/transfer rally/system rally/owners rally/editor rally/draw rally/element rally/test))

@title[#:tag "text-overlay"]{Where a position is on screen, and drawing over a text}
@declare-exporting[rally/editor]
@margin-note{Everything here may still change before the first stable release.}

A program can ask a @racket[text-view] where a position of its text is drawn, and draw over the text there: a note beside
a word, a mark at a place, an arrow from a name to where it is used.
@racketblock[
(define (underline-first-word g where)
  (for ([r (in-list (where 0 4))])
    (fill-rect! g "red" (rect-x r) (+ (rect-y r) (rect-h r) -2) (rect-w r) 1)))
(text-view (text-document "Dear all,") #:overlay underline-first-word)]

The @racket[#:overlay] of a @racket[text-view] is a procedure of a drawing surface and a procedure @racket[_where]. The view
calls it each time it is painted, after the text and the elements in it, and so again when the view scrolls and when the
text changes. @racket[(_where _position)] is @racket[text-view-position-rect] of this view, and
@racket[(_where _from _to)] is its @racket[text-view-range-rects]. What it draws is cut at the edges of the text's column.
It takes no part in layout and gets no input. It may draw by the view's text and by nothing else that changes: to draw
something else, give the view another procedure. @filepath{rally-demo/gallery/text-overlay.rkt} draws arrows this way.

Rectangles and points are in the view's own coordinates, from its top left corner, as its painter's are.

@defproc[(text-view-position-rect [view text-view?] [position exact-nonnegative-integer?] [affinity affinity/c 'after])
         (or/c #f rect?)]{Where a caret at @racket[position] would be drawn: one pixel wide and as high as its row. Where a row
ends and the next goes on in the same line, @racket[affinity] says which of the two is meant. The result is @racket[#f]
when the position is inside a fold or inside text that something else is shown for, when its row is not in view, when
it is past the end of the text, and before the view has been laid out. While an input method composes, positions are
still those of the document.}
@defproc[(text-view-range-rects [view text-view?] [from exact-nonnegative-integer?] [to exact-nonnegative-integer?])
         (listof rect?)]{A rectangle for each piece of each row in view that shows the text from @racket[from] to
@racket[to]. A range that goes over several rows has one for each, and text of both directions in one row may have
more. It is empty when none of the range is in view.}
@defproc[(text-view-position-at [view text-view?] [x real?] [y real?]) (or/c #f exact-nonnegative-integer?)]{The position
nearest the point: in the row at @racket[y], or the first or the last one when the point is above or below them, and
between the two characters nearest @racket[x]. @racket[#f] before the view has been laid out.}
