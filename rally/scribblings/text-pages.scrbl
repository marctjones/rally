#lang scribble/manual
@; A document in pages (rally #436). Included by rally.scrbl.
@(require scribble/example (for-label racket/base racket/contract/base rally rally/grid rally/dock rally/documents rally/print rally/forms rally/transfer rally/system rally/owners rally/editor rally/draw rally/element rally/test))
@(define ev (make-base-eval))
@(ev '(require rally rally/print rally/editor rally/test))

@title[#:tag "text-pages"]{A document in pages}
@declare-exporting[rally/editor]
@margin-note{Everything here may still change before the first stable release.}

Give a @racket[text-view] a @racket[page-setup] as its @racket[#:pages] and its document is on sheets of paper, one below another, and is edited there
as anywhere else. With @racket[#f] it is one column again; the caret and what Undo knows stay. @racket[#:pages-across] puts several sheets side by side,
in rows from the first page on: a number of them, or with @racket['fit] as many as the view has room for at its @racket[#:zoom] (rally #521).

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
                     [#:header header (or/c #f procedure?) #f]
                     [#:footer footer (or/c #f procedure?) #f]
                     [#:header-distance header-distance (or/c #f (and/c rational? (>=/c 0))) #f]
                     [#:footer-distance footer-distance (or/c #f (and/c rational? (>=/c 0))) #f]
                     [#:first-number first-number (or/c #f exact-nonnegative-integer?) #f]
                     [#:foot foot (or/c #f (-> any/c (or/c #f string? rich-text? editor-state? margin-text?))) #f]
                     [#:foot-separator foot-separator (or/c #f (-> boolean? (or/c #f string? rich-text? editor-state?))) #f]
                     [#:sections sections (hash/c any/c page-setup? #:immutable #t) (hash)])
         page-setup?]{Paper, in points, 72 to the inch. @racket['default] is the size that the print system starts with; a pair is a
width and a height. @racket[margins] is one number for all sides, or the top, right, bottom and left one.

@racket[scale] is how many pixels of a view a point is. It is 1 for a text whose sizes are in points, and @racket[4/3] for one that is
made for 96 pixels to the inch, as those of a word processor and a web page are: a sheet is then that much larger in the view, and is printed as large as the paper is, with the same
lines on each page.

@racket[header] and @racket[footer] are given the number of a page, from 1, and how many there are, and one that takes three arguments is given a
@racket[page-info] too. They answer a string, a rich text, an editor state, a @racket[margin-text], which can be edited in the page, a @racket[page-line], or @racket[#f] for nothing. A string that they answer is centered in the
upper or the lower margin, and a rich text stands there as its own attributes say. An editor state is shown with what its own extensions decorate it with, as a
@racket[decoration-provider] does with fonts, colors and pictures; elements in it are not shown. Give the same state again for a page that says the same, so that it
is laid out once. A @racket[page-line] has a part at the left, in the middle and at the right. While the pages are being worked out the
count is an estimate, or what it was before the last edit.

Without a distance they are in the middle of the margin, and what is higher than the margin is cut. With @racket[header-distance] the header starts that
far below the paper's upper edge, and with @racket[footer-distance] the footer ends that far above the lower one. One that needs more than the margin then takes it from the text of its own page,
and of no other: a letterhead on the first page moves the text of the first page. It takes three quarters of the text's room at the most. Its height is asked for before the number of
pages is known, with a count of a thousand more than the page's number, so what it says of the count must not change how many lines it has.

@racket[first-number] is the number of the first page. @racket[#f] is 1, or in a section one more than the page before has.

@racket[foot] and @racket[foot-separator] say what stands at the foot of the pages, as below.

@racket[sections] says how the parts of a document differ, as below. All of them have the same @racket[scale], and none has sections, a foot or a separator of its own.}

@bold{Sections.} A section starts with a paragraph that has the attribute @racket['section], a name, and goes on to the next paragraph that has one. It starts a page. The
@racket[#:sections] of the view's setup have a @racket[page-setup] for each name: its paper, margins, header, footer and numbers. What is before the first section goes by the view's
setup itself, and a name that has no setup starts nothing. In a table only the first paragraph of the first cell can start one, so a table is in one section. Sheets of several widths are centered
below one another, side by side a row of them is as high as its highest, and a page that lies on its side is printed so.

@examples[#:eval ev #:label "A plan on its side after the memo, with numbers of its own:"
(define differing
  (page-setup #:paper '(180 . 240) #:margins 30
              #:footer (lambda (page count) (format "~a" page))
              #:sections (hash 'plan (page-setup #:paper '(240 . 150) #:margins 30 #:first-number 1
                                                 #:footer (lambda (page count) (format "Plan, ~a" page))))))
(define plan-view
  (text-view (text-document "The memo\nThe plan\nRooms and tables\n" #:extensions (list (rich-text-extension)))
             #:pages differing))
(define plan-window (make-headless plan-view #:width 300 #:height 440 #:theme light-theme))
(define document (text-view-document plan-view))
(text-view-dispatch! plan-view
                     (rich-text-transaction document (set-paragraph-attributes (state-rich-text document) 9 9 (hash 'section 'plan))))
(headless-frame! plan-window)
(headless-picture plan-window)
(page-info-section (text-view-page-info plan-view 2))]

@bold{The foot of a page.} Something can stand at the foot of the page that a place in the text is on, and go with it to another page: a footnote, a source, a translation. The
place is a character with the property @racket['foot], a name, which may be any value, and the setup's @racket[#:foot] answers what stands there for that name: a string, a rich text, an
editor state, a @racket[margin-text], or @racket[#f] for nothing. The room that it needs is taken from the page's text. What such a text is, how it is numbered and what happens to it
when its character is deleted is the program's.

They stand in the order of their characters, and a name that is on a page more than once stands there once. What does not fit goes on at the foot of the next page, before what belongs there; pages past the text's end hold what is
still left. The foot takes three quarters of the room at the most, and leaves the first row of the page's text. A line whose character does not find room for the first row of its text goes to the next page
with it. @racket[foot-separator] answers what stands between the page's text and the foot, on each page that has one. It is given whether the foot starts with what goes on from the page before.

Both are asked again and again while pages are worked out, so they answer the same for the same arguments. To show another text, give the view another setup.
In a view without pages nothing of it shows.

@examples[#:eval ev #:label "A note, with its number shown in the place of its character:"
(define mark (string #\uFFFC))
(define noted-text (string-append "The library is closed on Friday" mark ".\nIt opens again on Monday at nine."))
(define noted-document
  (let* ([document (text-document noted-text #:extensions (list (rich-text-extension)))]
         [change (rich-text-change (changes-empty (string-length noted-text)) (list (property-step 31 32 'foot 'friday)))])
    (apply-transaction document (rich-text-transaction document change #f))))
(define note (text-document "For the inventory.\n"))
(define noted-view
  (text-view noted-document
             #:decorations (decoration-set (list (replace-range 31 32 "¹")))
             #:pages (page-setup #:paper '(260 . 190) #:margins 34
                                 #:foot (lambda (name)
                                          (and (eq? name 'friday)
                                               (margin-text note #:name "Note 1"
                                                            #:decorations (decoration-set (list (line-decoration 0 #:prefix "¹ ")))))))))
(define noted-window (make-headless noted-view #:width 320 #:height 230 #:theme light-theme))
(headless-picture noted-window)]

@bold{Texts that are edited in a margin.} A header, a footer or a text at the foot that is answered as a @racket[margin-text] is edited where it stands. A double click on a header or a footer opens it, and a click on a
text at the foot; a program opens it with @racket[text-view-edit-margin!]. Escape, or a press on the document's own text, goes back to that. While it is open it is a text view of its own, inside the page, so a
program's commands for a text view work in it. A header that is the same on many pages is edited on one, and shows the edit on all.

@defproc[(margin-text [document editor-state?]
                      [#:on-change on-change (or/c #f (-> editor-state? transaction? any)) #f]
                      [#:on-selection on-selection (or/c #f (-> number? number? any)) #f]
                      [#:decorations decorations (or/c decoration-set? procedure? (listof (or/c decoration-set? procedure?))) '()]
                      [#:name name (or/c #f string?) #f])
         margin-text?]{A text in a margin or at the foot of a page that can be edited there. The @racket[document] ends with a line break, which closes its last line and always stays: the caret does not go behind it, and an edit that takes it away is refused.

@racket[on-change] is called as that of a @racket[text-view] is, with the new document and the transaction. The program stores it, and gives the view a setup that answers with it. Without @racket[on-change]
the text can be selected and copied, but not changed. @racket[decorations] are shown as well as those that the document's extensions provide; a note's number is one. Give the same document and the same decorations
again for a text that looks the same, so that it is laid out once. @racket[name] is what a screen reader calls it while it is edited. A @racket[page-line] cannot have one as a part.}
@deftogether[(@defproc[(margin-text? [v any/c]) boolean?]
              @defproc[(margin-text-document [text margin-text?]) editor-state?]
              @defproc[(margin-text-on-change [text margin-text?]) (or/c #f procedure?)]
              @defproc[(margin-text-on-selection [text margin-text?]) (or/c #f procedure?)]
              @defproc[(margin-text-decorations [text margin-text?]) (or/c decoration-set? procedure? (listof (or/c decoration-set? procedure?)))]
              @defproc[(margin-text-name [text margin-text?]) (or/c #f string?)])]{Whether @racket[v] is one, and its parts.}
@defproc[(text-view-edit-margin! [view text-view?] [side (or/c 'header 'footer 'foot)] [where any/c]) (or/c #f text-view?)]{Opens a text for editing, with the caret at its end, and answers the text view that edits it. For
@racket['header] and @racket['footer] @racket[where] is the page, from 1, and for @racket['foot] it is the name. It is @racket[#f] when there is no @racket[margin-text] there, or the view has no pages or was not laid out yet.}
@defproc[(text-view-margin-view [view text-view?]) (or/c #f text-view?)]{The text view that edits a text in a margin or at the foot now, or @racket[#f]. The view's @racket[#:on-margin] is called with it when
one is opened, and with @racket[#f] when it is closed.}
@defproc[(text-view-close-margin! [view text-view?]) any]{Closes it. The focus goes back to @racket[view] when it was in there.}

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
              @defproc[(page-setup-footer [setup page-setup?]) (or/c #f procedure?)]
              @defproc[(page-setup-header-distance [setup page-setup?]) (or/c #f (and/c rational? (>=/c 0)))]
              @defproc[(page-setup-footer-distance [setup page-setup?]) (or/c #f (and/c rational? (>=/c 0)))]
              @defproc[(page-setup-first-number [setup page-setup?]) (or/c #f exact-nonnegative-integer?)]
              @defproc[(page-setup-foot [setup page-setup?]) (or/c #f procedure?)]
              @defproc[(page-setup-foot-separator [setup page-setup?]) (or/c #f procedure?)]
              @defproc[(page-setup-sections [setup page-setup?]) (hash/c any/c page-setup? #:immutable #t)])]{Its parts, the size, the margins and the distances in points.}
@deftogether[(@defproc[(page-info? [v any/c]) boolean?]
              @defproc[(page-info-number [info page-info?]) exact-nonnegative-integer?]
              @defproc[(page-info-sheet [info page-info?]) exact-positive-integer?]
              @defproc[(page-info-section [info page-info?]) any/c]
              @defproc[(page-info-section-page [info page-info?]) exact-positive-integer?]
              @defproc[(page-info-section-count [info page-info?]) exact-positive-integer?]
              @defproc[(page-info-setup [info page-info?]) page-setup?])]{What a page is: the number that it has; which page of the document it is, from 1; the name of its
section, or @racket[#f] before the first; which page of the section it is and how many those are, an estimate as the count of all is; and the setup that it goes by.}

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
@defproc[(text-view-page-info [view text-view?] [page exact-positive-integer?]) (or/c #f page-info?)]{What the page is that is the @racket[page]th of all, or @racket[#f] when there
are fewer, or the view has none. It works out the pages before it.}
@defproc[(text-view-scroll-to-page! [view text-view?] [page exact-positive-integer?]) any]{Scrolls to the upper edge of a page, or to the end when there are
fewer.}

@defproc[(paginate-text [document editor-state?] [setup page-setup?]
                        [#:font font (or/c #f font?) #f]
                        [#:line-spacing line-spacing (>=/c 1) 1.25]
                        [#:paragraph-space paragraph-space (or/c 'both 'larger) 'both]
                        [#:decorations decorations (or/c decoration-source/c (listof decoration-source/c)) '()]
                        [#:floating floating (or/c #f (-> any/c (or/c #f floating?))) #f]
                        [#:theme theme theme? light-theme])
         (listof print-page?)]{The pages of a document, for @racket[print-pages!] and @racket[pages->pdf]. They are those that a text view shows with the same setup, font, line
spacing, paragraph space, decorations and @racket[floating] (@secref["text-floating"]).}
@examples[#:eval ev
(length (paginate-text (text-view-document memo) setup))]

A long document takes a while: some hundred pages a second. Until then nothing else happens in the program's windows, unless the pages are made with
@racket[paginate-text-soon].

@(close-eval ev)
