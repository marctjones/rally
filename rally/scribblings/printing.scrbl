#lang scribble/manual
@; Pages, PDF and the print dialog (rally #283). Included by rally.scrbl.
@(require "constructor-entry.rkt" (for-label racket/base racket/contract/base rally rally/grid rally/dock rally/documents rally/print rally/forms rally/transfer rally/system rally/owners rally/editor rally/draw rally/element rally/test))

@title[#:tag "printing"]{Printing}
@declare-exporting[rally/print]
@defmodule[rally/print #:no-declare]

A tree of elements becomes pages of paper with @racket[paginate], and the system's own print dialog takes them:

@racketblock[
(define (print! w lines)
  (define pages
    (paginate (apply column (for/list ([l lines]) (text l #:wrap? #t)))
              #:footer (lambda (n count) (text (format "~a of ~a" n count) #:align 'center))))
  (unless (print-pages! w pages #:title "Report")
    (write-file! "report.pdf" (lambda (out) (write-bytes (pages->pdf pages) out)))))]

What is printed is a tree of its own, made for paper, and not the one in the window: an element has one place, and a page has no
scroll bars. A view of rows that makes only the ones in sight, such as @racket[list-view], prints only those. The document of a
@racket[text-view] is printed with @racket[paginate-text], or with @racket[paginate-text-soon] while the window goes on (@secref["text-pages"]).

@defproc[(paginate [view element?]
                   [#:paper paper (or/c 'default 'a4 'a3 'a5 'letter 'legal (cons/c (and/c rational? positive?) (and/c rational? positive?))) 'default]
                   [#:margins margins (and/c rational? (>=/c 0)) 54]
                   [#:theme theme theme? light-theme]
                   [#:header header (or/c #f (-> exact-positive-integer? exact-positive-integer? (or/c #f element?))) #f]
                   [#:footer footer (or/c #f (-> exact-positive-integer? exact-positive-integer? (or/c #f element?))) #f])
         (listof print-page?)]{The pages that @racket[view] fills. It is laid out as wide as the paper is between its margins and as
high as it gets. A page ends above a line of text, a picture or a small shape that would not fit whole; only what is higher than
a page is cut.

A unit of the tree is a point, 72 to the inch, so text of the usual size is large on paper. @racket['default] is the size the print
system starts with. A pair is a width and a height in points; the wider first makes a page that lies on its side. The margins are
in points too, the same on every side. @racket[header] and @racket[footer] are given the number of a page, from 1, and how many
there are, and what they answer goes in the middle of the upper and the lower margin.

@racket[view] may be in no window, now; afterwards it may go in one. Pages are immutable values, so
@racket[(append (paginate a) (paginate b))] starts @racket[b] on a new page.

An element with @racket[#:page-break-before? #t] is the first on its page, wherever it is in the tree. In a window the property
changes nothing.

@racketblock[
(paginate (column (text "The year")
                  (column #:page-break-before? #t (text "The rooms") (text "Three of them"))))]}

@defproc[(page-setup-dialog [#:open? open? (or/c boolean? signal?) #f]
                            [#:on-dismiss on-dismiss (or/c #f (-> any)) #f]
                            [#:paper paper (or/c 'default 'a4 'a3 'a5 'letter 'legal (cons/c (and/c rational? positive?) (and/c rational? positive?))) 'default]
                            [#:margins margins (and/c rational? (>=/c 0)) 54]
                            [#:on-choose on-choose (or/c #f (-> (or/c 'default 'a4 'a3 'a5 'letter 'legal (cons/c (and/c rational? positive?) (and/c rational? positive?))) (and/c rational? (>=/c 0)) any)) #f])
         element?]{A dialog in which a person chooses the paper and the margins, in points. Choosing calls @racket[on-choose] with those two, then @racket[on-dismiss].}

@defproc[(paginate-text-soon [document editor-state?] [setup page-setup?]
                             [on-pages (-> (listof print-page?) any)]
                             [#:on-progress on-progress (-> (real-in 0 1) any) void]
                             [#:on-problem on-problem (-> any/c any) raise]
                             [#:font font (or/c #f font?) #f]
                             [#:line-spacing line-spacing (>=/c 1) 1.25]
                             [#:paragraph-space paragraph-space (or/c 'both 'larger) 'both]
                             [#:decorations decorations (or/c decoration-source/c (listof decoration-source/c)) '()]
                             [#:floating floating (or/c #f (-> any/c (or/c #f floating?))) #f]
                             [#:theme theme theme? light-theme])
         (-> void?)]{The pages of a document, as @racket[paginate-text] gives them, made a few milliseconds at a time at the turns of the host's loop, between which windows are drawn and hear the person.
It returns at once. @racket[on-pages] is called with the pages once all are made, and before that @racket[on-progress] now and then with how much is done, from 0
to 1. The answer is a procedure that ends the work when it is called before then; @racket[on-pages] is not called after it. Both are for the
@tech{interface thread}. The pages are those of @racket[document] as it was given: what is typed meanwhile is not on them.

An error, as of a header's procedure, ends the work. @racket[on-problem] is called with what was raised, in place of @racket[on-pages], so that a window that shows how far the
work is can say so. Without it the error is reported as that of any callback is.}

@racketblock[
(define stop!
  (paginate-text-soon (text-view-document view) setup
                      #:on-progress (lambda (done) (signal-set! progress-done done))
                      (lambda (pages) (print-pages! window pages #:title "Report"))))
(code:comment "for a Cancel button")
(button "Cancel" #:action stop!)]

@defproc[(print-pages! [window window?] [pages (and/c (listof print-page?) pair?)]
                       [#:for-paper for-paper (or/c #f (-> real? real? (and/c (listof print-page?) pair?))) #f]
                       [#:title title string? ""] [#:on-progress on-progress (-> (real-in 0 1) any) void] [#:then then (-> boolean? any) void]) boolean?]{Shows the system's print dialog over
@racket[window] and returns at once: @racket[#t], or @racket[#f] when the system has no such dialog, and then nothing happens. The
dialog of GTK needs GTK 4.14. When the person has decided, @racket[then] is called with whether the pages were printed or
saved. @racket[title] is the name of the job in the printer's queue.

The dialog starts with the paper of the first page. When the person chooses other paper there, @racket[for-paper] is called with its
width and height in points, as it lies, and gives the pages to print, as with @racket[(lambda (w h) (paginate report #:paper (cons w h)))]. Without
@racket[for-paper], pages larger than the paper are made smaller. On macOS the dialog offers no other paper: a program's own page setup does (@racket[page-setup-dialog]).

The program goes on while the pages are drawn, one at a time, and no more than one page's pictures are held meanwhile. On macOS and
Linux the pages first go to a file, and then the dialog shows, so with many pages it comes a while after @racket[print-pages!] returned. With
@racket[for-paper], the dialog of GTK shows before that. On Windows the dialog always comes first, and the pages are drawn once the person has decided.
A page's drawing that raises ends the job: @racket[then] is called with @racket[#f].

After each page @racket[on-progress] is called with how much of them is drawn, and with 1 once all are, which on macOS is just before the
dialog shows. A program with many pages shows that, so that nobody takes the wait for a command that did nothing:

@racketblock[
(define done (signal #f))       (code:comment "#f while nothing is drawn")
(define (print-scans!)
  (signal-set! done 0)
  (print-pages! window pages #:title "Scans"
                #:on-progress (lambda (d) (signal-set! done (and (< d 1) d)))
                #:then (lambda (printed?) (signal-set! done #f))))
(text (signal-map (lambda (d) (if d (format "Preparing ~a%" (round (* 100 d))) "")) done))]

On Windows, a program that ends before all pages are sent to the printer sends the rest first. There
 the text goes to the printer as text, in its own fonts, so a PDF printed there can be searched. A font whose licence keeps it out of
documents goes as outlines, and blurred shadows, letters in colours and
shapes that are see-through together go as pictures. Should Windows take no such document, each page goes as a picture.}

@defproc[(pages->pdf [pages (and/c (listof print-page?) pair?)]
                     [#:title title string? ""] [#:author author string? ""] [#:subject subject string? ""]
                     [#:language language string? ""] [#:created created (or/c #f date?) #f] [#:modified modified (or/c #f date?) #f]) bytes?]{The bytes of a PDF with these
pages, whose text can be searched and copied. It holds the thread until all are drawn: for many pages, or pages of pictures, there is
@racket[pages->pdf-soon].

A screen reader can read it as a document. The pages of @racket[paginate] and @racket[paginate-text] say what is a heading, a paragraph, a list, a table with
its headings, a note at a page's foot, a link that can be followed, and what a picture shows, in the order they are read. Headings are the PDF's bookmarks too. In a document
all of that is there already. In a tree, a @racket[text] with the style class @racket['title] or @racket['display] is a heading, one with
@racket['subtitle] a heading below it, and an @racket[image] is told by its @racket[#:name]. A picture without a name or a description is taken for decoration, as headers and footers are.
A page that a program draws itself is one paragraph.

@racket[language] is the one the text is in, as @racket["en-CA"] or @racket["fr"]: a screen reader chooses its voice by it, so say it. What is not said is left out of the file.

@racketblock[
(pages->pdf (paginate-text (text-view-document report) setup)
            #:title "The year" #:author "The library" #:language "en-CA" #:created (current-date))]

A picture that @racket[read-picture] read from a JPEG file is in the PDF as that very file.}

@defproc[(pages->pdf-soon [pages (and/c (listof print-page?) pair?)] [out output-port?] [on-done (-> any)]
                          [#:on-progress on-progress (-> (real-in 0 1) any) void] [#:on-problem on-problem (-> any/c any) raise]
                          [#:title title string? ""] [#:author author string? ""] [#:subject subject string? ""]
                     [#:language language string? ""] [#:created created (or/c #f date?) #f] [#:modified modified (or/c #f date?) #f]) (-> void?)]{Writes to
@racket[out] the PDF that @racket[pages->pdf] makes, a page at a time at the turns of the host's loop, between which windows are drawn and hear
the person. It returns at once. A page is drawn when its turn comes, and what it drew is let go of before the next, so 200 pages with a picture
each take no more memory than ten. @racket[on-progress] is called after each page with how much is done, and @racket[on-done] once the file is whole; @racket[out] stays
open, for @racket[on-done] to close.

The answer is a procedure that ends the work when it is called before then. Nothing is called after it, and what is in @racket[out] is not a whole
file. An error, of a page's drawing or of @racket[out], ends the work too: @racket[on-problem] is called with what was raised, in place of @racket[on-done]. Without it the error is reported as that of any callback is. All of these are called on the @tech{interface thread}.

@racketblock[
(define out (open-output-file "scans.pdf" #:exists 'truncate))
(pages->pdf-soon pages out
                 #:on-progress (lambda (done) (signal-set! progress-done done))
                 (lambda () (close-output-port out)))]}

@defstruct*[print-page ([width (and/c rational? positive?)] [height (and/c rational? positive?)] [draw (-> gfx? any)])]{A page, in points.
@racket[draw] paints it, with a unit of the @racket[gfx?] a point and the page's upper left corner at 0, 0. A program can make
pages of its own, and mix them with those of @racket[paginate].}

@section[#:tag "printing-in-a-test"]{In a test}
@declare-exporting[rally/test]

@defparam[current-print-answer answer (-> string? (listof print-page?) (or/c boolean? (cons/c real? real?)))]{What the
headless host's print dialog answers for a title and pages. A pair is the width and height of the paper that the person chose and printed on. By default it is @racket[#f], as when the person cancels.}
