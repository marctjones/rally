#lang scribble/manual
@; Pictures and boxes beside or over a text (rally #537). Included by rally.scrbl.
@(require scribble/example (for-label racket/base racket/contract/base rally rally/grid rally/dock rally/documents rally/print rally/forms rally/transfer rally/system rally/owners rally/editor rally/draw rally/element rally/test))
@(define ev (make-base-eval))
@(ev '(require rally rally/draw rally/editor rally/test))

@title[#:tag "text-floating"]{Pictures and boxes beside a text}
@declare-exporting[rally/editor]
@margin-note{Everything here may still change before the first stable release.}

A picture or an element can stand at a place of its own while the text goes round it, stops above it and goes on below, or runs over or under it. It belongs to a character of the text, which has
the property @racket['floating], a name that may be any value. The view's @racket[#:floating] is a procedure that answers what stands there for a name: a @racket[floating], or @racket[#f] for
nothing.

So it moves with its paragraph, and is copied, deleted and undone with the text. An object replacement character, @racket[#\uFFFC], that has the property takes no room in its line. A press on
such a picture selects its character, so that Delete takes the picture away.

@examples[#:eval ev #:label "A picture at the right, with the text round it:"
(define hill
  (render-picture 90 60 (lambda (g) (fill-rect! g "lightblue" 0 0 90 60) (fill-rounded-rect! g "seagreen" 10 25 110 80 40))))
(define walk-text (string-append (string #\uFFFC) "The path goes up behind the mill. From the top there is a view over the valley, and on clear days as far as the sea."))
(define walk
  (let* ([document (text-document walk-text #:extensions (list (rich-text-extension)))]
         [change (rich-text-change (changes-empty (string-length walk-text)) (list (property-step 0 1 'floating 'hill)))])
    (apply-transaction document (rich-text-transaction document change #f))))
(define walk-view
  (text-view walk #:floating (lambda (name) (and (eq? name 'hill) (floating (inline-image hill #:description "A hill") #:x 'right #:y 4)))))
(define walk-window (make-headless walk-view #:width 300 #:height 150 #:theme light-theme))
(headless-picture walk-window)]

@defproc[(floating [content (or/c inline-image? inline-view?)]
                   [#:stands stands (or/c 'beside 'between 'over 'under) 'beside]
                   [#:x x (or/c rational? 'left 'center 'right) 'right]
                   [#:x-from x-from (or/c 'text 'page) 'text]
                   [#:y y (or/c rational? 'top 'center 'bottom) 0]
                   [#:y-from y-from (or/c 'paragraph 'line 'text 'page) 'paragraph]
                   [#:apart apart (and/c rational? (>=/c 0)) 8])
         floating?]{What stands beside, over or under a text, and where.

@racket[stands] says what the text does. With @racket['beside] the rows next to it are shorter. They are on one side of it, the wider one, and go on below it where less than an inch is left.
With @racket['between] no row is next to it. @racket['over] and @racket['under] the text it takes no room, and no row changes.

@racket[x] is how far right of the left edge it starts, or the place between the two edges: of the column of text, or with @racket[x-from] @racket['page] of the paper. @racket[y] is how far down it
starts, from the first line of its paragraph, from the @racket['line] that its character is in, from where the @racket['text] of the page starts, or from the upper edge of the @racket['page]. By
the last two it may also be at the top, in the middle or at the bottom. Both may be below 0. Lengths are in the pixels that the text is laid out in, as those of a picture in a line are.

What the text makes room for stands by its paragraph: rows that went by a place on the page would change where the pages end, and with that the place. An element cannot stand under the text. Either is
an error. In a view without pages what goes by the page stands by its paragraph.

@racket[apart] is what is left free on all sides of what the text makes room for.}

@deftogether[(@defproc[(floating? [v any/c]) boolean?]
              @defproc[(floating-content [f floating?]) (or/c inline-image? inline-view?)]
              @defproc[(floating-stands [f floating?]) (or/c 'beside 'between 'over 'under)]
              @defproc[(floating-x [f floating?]) (or/c rational? 'left 'center 'right)]
              @defproc[(floating-x-from [f floating?]) (or/c 'text 'page)]
              @defproc[(floating-y [f floating?]) (or/c rational? 'top 'center 'bottom)]
              @defproc[(floating-y-from [f floating?]) (or/c 'paragraph 'line 'text 'page)]
              @defproc[(floating-apart [f floating?]) (and/c rational? (>=/c 0))])]{Whether a value is one, and its parts.}

On pages, a paragraph goes to the next page when what stands beside it has no room on this one. A table, a page that a person started and the end of the text come below such a box. In a table's cell it takes no room.
A picture is cut at the edge of the paper. An element is not, and is always over the text.

In a header, a footer or a text at the foot (@secref["text-pages"]) pictures stand the same way, for the characters of that text: a sign in the corner of the paper, or a pale word under the text of every page.
Elements do not show there. @racket[paginate-text] and @racket[paginate-text-soon] take the same @racket[#:floating].

The procedure is asked again and again, so it answers the same for the same name. To show something else, or the same elsewhere, give the view another procedure.

@(close-eval ev)
