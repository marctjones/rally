#lang scribble/manual
@; Included by rally.scrbl after "Filters"
@(require (for-label racket/base racket/contract/base rally rally/draw))

@title[#:tag "clipboard"]{The clipboard}
@declare-exporting[rally]
@margin-note{Everything here may still change before the first stable release.}

What is copied is a @deftech{clip}: one value that holds the same content in several forms. A program that pastes asks
for the forms it understands, best first, and gets the first one the clipboard holds:
@racketblock[
(set-clipboard! (clip (as-html "<b>Total:</b> 12") (as-text "Total: 12")))
(request-clipboard '(html text)
                   (lambda (form value)
                     (case form
                       [(html) (paste-html! value)]
                       [(text) (paste-text! value)]
                       [else (void)])))]
Nothing waits for the clipboard, because a system may answer only after another program has handed its content over.
The procedure given runs once, at once or later on the interface thread; code that must have the answer before it goes
on uses @racket[wait-for-answer].

@defthing[clip-form/c flat-contract?]{A form's name. The value of each:
@itemlist[
@item{@racket['text]: a string.}
@item{@racket['html]: a string, a fragment or a whole document.}
@item{@racket['rtf]: a string of RTF, which is ASCII.}
@item{@racket['picture]: a picture.}
@item{@racket['files]: a list of complete paths, as strings when read.}
@item{A string such as @racket["org.example.rows"], a reverse domain name: a form of the program's own, whose value is
bytes that only programs that know the name read.}]}

@defproc[(clip [part clip-part?] ...) clip?]{A clip of the parts, the form a reader should prefer first. Of two parts
with one form the first counts. A clip cannot change.}
@deftogether[(@defproc[(as-text [text (or/c string? (-> string?))]) clip-part?]
              @defproc[(as-html [html (or/c string? (-> string?))]) clip-part?]
              @defproc[(as-rtf [rtf (or/c string? (-> string?))]) clip-part?]
              @defproc[(as-picture [picture (or/c picture? (-> picture?))]) clip-part?]
              @defproc[(as-files [paths (or/c (listof path-string?) (-> (listof path-string?)))]) clip-part?]
              @defproc[(as-own [form string?] [content (or/c bytes? (-> bytes?))]) clip-part?])]{A part of a clip in one
form. A procedure makes the value when it is wanted, at most once, so a form that is costly to make costs nothing until
something reads it. A host that cannot wait for another program to ask calls the procedure when the clip is copied; the
Mac's does.}
@defproc[(clip? [v any/c]) boolean?]{}
@defproc[(clip-forms [c clip?]) (listof clip-form/c)]{The forms a clip has, in its order.}
@defproc[(clip-ref [c clip?] [form clip-form/c]) any/c]{The clip's value in a form, or @racket[#f] when it has none.}
@defproc[(clip-first [c clip?] [wanted (listof clip-form/c)]) (values (or/c #f clip-form/c) any/c)]{The first of
@racket[wanted] that the clip has, and its value; or @racket[#f] twice.}

@defproc[(set-clipboard! [c clip?]) any]{Puts a clip on the current clipboard.}
@defproc[(request-clipboard [wanted (listof clip-form/c)] [on-answer (-> (or/c #f clip-form/c) any/c any)]) any]{Asks the
current clipboard for the first of @racket[wanted] that it holds. @racket[on-answer] is called once with the form and
its value, or with @racket[#f] twice.}
@defproc[(request-clipboard-forms [on-forms (-> (listof clip-form/c) any)]) any]{Asks which forms the current clipboard
holds, best first. A form of another program's own is listed when its name is a reverse domain name.}
@defproc[(copy-to-clipboard! [text string?]) any]{Puts plain text on the current clipboard.}
@defproc[(call-with-clipboard-text [on-text (-> (or/c #f string?) any)]) any]{Asks the current clipboard for plain text:
@racket[on-text] gets the string, or @racket[#f]. Paste in text fields, text views and a grid's cell editor uses it.}

@defstruct*[clipboard ([read (-> (listof clip-form/c) (-> (or/c #f clip-form/c) any/c any) any)]
                       [write (-> clip? any)]
                       [forms (-> (-> (listof clip-form/c) any) any)])]{A clipboard: three procedures, none of which
waits. @racket[read] and @racket[forms] call what they are given once, at once or later. Each host has one for its
system as a host service.}
@defproc[(memory-clipboard [content (or/c #f string? clip?) #f]) clipboard?]{A clipboard that keeps its clip in memory
and answers at once, for a program or a test that wants its own. The headless host has one.}
@defparam[current-clipboard c clipboard?]{The clipboard in use. At first it is the system's in a program with a window,
and one in memory in a program without, such as a headless test.}

All the forms reach other programs, on every system. A picture is copied as PNG, and on Windows as a bitmap on white too, for
the programs that know only that; it is read from PNG, or from TIFF on macOS, a bitmap on Windows and JPEG, BMP or GIF on Linux.
