#lang scribble/manual
@; A document in pages (rally #436). Included by rally.scrbl.
@(require scribble/example (for-label racket/base racket/contract/base rally rally/editor rally/draw rally/element rally/test))
@(define ev (make-base-eval))
@(ev '(require rally rally/editor rally/test))

@title[#:tag "text-pages"]{A document in pages}
@declare-exporting[rally/editor]
@margin-note{Everything here may still change before the first stable release.}

Give a @racket[text-view] a @racket[page-setup] as its @racket[#:pages] and its document is on sheets of paper, one below another, and is edited there
as anywhere else. With @racket[#f] it is one column again; the caret and what Undo knows stay.

@examples[#:eval ev #:label "A memo on small paper:"
(define setup
  (page-setup #:paper '(260 . 170) #:margins 34
              #:footer (lambda (page count)
                         (page-line #:left "Library" #:right (format "Page ~a of ~a" page count)))))
(define memo
  (text-view (text-document "Memo\nThe library is closed on Friday.\nIt opens again on Monday at nine.\nThe librarian"
                            #:extensions (list (rich-text-extension)))
             #:pages setup))
(define memo-window (make-headless memo #:width 320 #:height 330 #:theme light-theme))
(headless-picture memo-window)
(text-view-page-count memo)]

@defproc[(page-setup [#:paper paper (or/c 'default 'a4 'a3 'a5 'letter 'legal (cons/c (and/c rational? positive?) (and/c rational? positive?))) 'default]
                     [#:margins margins (or/c (and/c rational? (>=/c 0)) (list/c (and/c rational? (>=/c 0)) (and/c rational? (>=/c 0)) (and/c rational? (>=/c 0)) (and/c rational? (>=/c 0)))) 72]
                     [#:scale scale (and/c rational? positive?) 1]
                     [#:header header (or/c #f (-> exact-positive-integer? exact-positive-integer? (or/c #f string? rich-text? editor-state? page-line?))) #f]
                     [#:footer footer (or/c #f (-> exact-positive-integer? exact-positive-integer? (or/c #f string? rich-text? editor-state? page-line?))) #f])
         page-setup?]{Paper, in points, 72 to the inch. @racket['default] is the size that the print system starts with; a pair is a
width and a height. @racket[margins] is one number for all sides, or the top, right, bottom and left one.

@racket[scale] is how many pixels of a view a point is. It is 1 for a text whose sizes are in points, and @racket[4/3] for one that is
made for 96 pixels to the inch, as those of a word processor and a web page are: a sheet is then that much larger in the view, and is printed as large as the paper is, with the same
lines on each page.

@racket[header] and @racket[footer] are given the number of a page, from 1, and how many there are. A string that they answer is centered in the
upper or the lower margin, and a rich text stands there as its own attributes say. An editor state is shown with what its own extensions decorate it with, as a
@racket[decoration-provider] does with fonts, colors and pictures; elements in it are not shown. Give the same state again for a page that says the same, so that it
is laid out once. A @racket[page-line] has a part at the left, in the middle and at the right. What is higher than the margin is cut. They are not edited in the page. While the pages are being worked out the
count is an estimate, or what it was before the last edit.}
@defproc[(page-line [#:left left (or/c #f string? rich-text? editor-state?) #f]
                    [#:middle middle (or/c #f string? rich-text? editor-state?) #f]
                    [#:right right (or/c #f string? rich-text? editor-state?) #f]) page-line?]{What stands side by side in a header or a footer, on the left, in the
middle and on the right of the text's width, with the first lines on one line. Parts that would touch wrap: a short one keeps the width that it needs, and the others
share what is left.}
@deftogether[(@defproc[(page-line? [v any/c]) boolean?]
              @defproc[(page-line-left [line page-line?]) (or/c #f string? rich-text? editor-state?)]
              @defproc[(page-line-middle [line page-line?]) (or/c #f string? rich-text? editor-state?)]
              @defproc[(page-line-right [line page-line?]) (or/c #f string? rich-text? editor-state?)])]{Whether @racket[v] is one, and its parts.}
@defproc[(page-setup? [v any/c]) boolean?]{Whether @racket[v] is one.}
@deftogether[(@defproc[(page-setup-width [setup page-setup?]) (and/c rational? positive?)]
              @defproc[(page-setup-height [setup page-setup?]) (and/c rational? positive?)]
              @defproc[(page-setup-margins [setup page-setup?]) (list/c (and/c rational? (>=/c 0)) (and/c rational? (>=/c 0)) (and/c rational? (>=/c 0)) (and/c rational? (>=/c 0)))]
              @defproc[(page-setup-scale [setup page-setup?]) (and/c rational? positive?)]
              @defproc[(page-setup-header [setup page-setup?]) (or/c #f procedure?)]
              @defproc[(page-setup-footer [setup page-setup?]) (or/c #f procedure?)])]{Its parts, the size and the margins in points.}

@bold{Where a page ends.} A page holds as many rows as fit. It ends earlier for a paragraph that has @racket['page-break-before], so that a first or a last line
of a paragraph is not alone on a page, for one with @racket['keep-together], and for one that stays with the next: with
@racket['keep-with-next], or as a heading. These are paragraph attributes, set with @racket[set-paragraph-attributes]; a view without pages keeps
them. A row of a table goes to the next page whole, and only one higher than a page is divided. When the first paragraph of a row's first cell has
@racket['page-break-before] the row starts a page, so a whole table does by its first row. The rows that head a table, with @racket['heading-row] on their
breaks (see @racket[table-text]), stand again at the top of each page that the table goes on to, unless they take half a page or more. Those are painted
only: the caret, a selection and a screen reader are in the first ones, and an element in them is shown there alone. Lines and pages do not break exactly where another word
processor breaks them.

A page break may also stand inside a paragraph, as in a word processor: a character with the property @racket['page-break], @racket[#t], such as a
@racket[#\page]. The text behind it goes on at the top of the next page, in the same paragraph, so without an indent of its first line, a number or space above;
after a break at a paragraph's end the next one starts the page. In a view without pages, and in a table's cell, it ends a row. The
character takes no room; a decoration such as @racket[replace-range] shows something in its place.

Command-Return, or Control-Enter, starts a new page at the caret, in a document that has a @racket[rich-text-extension]. At the start of a paragraph
that starts a page already, it takes the break out. A program does it with @racket[(text-view-run! view 'page-break)], or with @racket[insert-page-break].

The view's @racket[#:zoom] draws the sheets, and all that is on them, that many times as large. Every line and page ends where it does at 1. An element in the text, such as a button,
has that much more room and keeps the size of its own letters.

In pages the view's @racket[#:wrap?], @racket[#:measure] and @racket[#:gutter] have no say. The theme styles the sheets as the part @racket['page] and what
they lie on as @racket['desk].

@defproc[(text-view-page-count [view text-view?]) (or/c #f exact-positive-integer?)]{How many pages the document has. It is @racket[#f] without
@racket[#:pages], and while they are being worked out, which goes on for a while after a long document was opened or changed. The view's
@racket[#:on-pages] is called with the number once it is known, and whenever it is another one.}
@defproc[(text-view-page-at [view text-view?] [position exact-nonnegative-integer?]) (or/c #f exact-positive-integer?)]{The page, from 1, that shows
@racket[position], or @racket[#f] without pages or before the view is laid out.}
@defproc[(text-view-scroll-to-page! [view text-view?] [page exact-positive-integer?]) any]{Scrolls to the upper edge of a page, or to the end when there are
fewer.}

@defproc[(paginate-text [document editor-state?] [setup page-setup?]
                        [#:font font (or/c #f font?) #f]
                        [#:line-spacing line-spacing (>=/c 1) 1.25]
                        [#:paragraph-space paragraph-space (or/c 'both 'larger) 'both]
                        [#:decorations decorations (or/c decoration-source/c (listof decoration-source/c)) '()]
                        [#:theme theme theme? light-theme])
         (listof print-page?)]{The pages of a document, for @racket[print-pages!] and @racket[pages->pdf]. They are those that a text view shows with the same setup, font, line
spacing, paragraph space and decorations.}
@examples[#:eval ev
(length (paginate-text (text-view-document memo) setup))]

A long document takes a while: some hundred pages a second. Until then nothing else happens in the program's windows, unless the pages are made with
@racket[paginate-text-soon].

@(close-eval ev)
