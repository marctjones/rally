#lang scribble/manual
@; Included by rally.scrbl
@(require (for-label racket/base racket/contract/base rally rally/grid rally/dock rally/documents rally/print rally/forms rally/transfer rally/system rally/owners rally/editor rally/draw rally/element rally/test))

@title[#:tag "clipboard"]{The clipboard}
@declare-exporting[rally/transfer]
@defmodule[rally/transfer #:no-declare]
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
@defproc[(clip-part? [v any/c]) boolean?]{Whether @racket[v] is a part of a clip.}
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
For plain text alone there are @racket[set-clipboard-text!] and @racket[request-clipboard-text].


All the forms reach other programs, on every system. A picture is copied as PNG, and on Windows as a bitmap on white too, for
the programs that know only that; it is read from PNG, or from TIFF on macOS, a bitmap on Windows and JPEG, BMP or GIF on Linux.
One that cannot be read, or has more pixels than @racket[current-picture-limit] of @racketmodname[rally/draw], is passed over, and the next form wanted is given.
So is a text, in any form, with more characters than @racket[current-text-limit].

@defparam[current-text-limit characters (or/c #f exact-positive-integer?) #:value 20000000]{How many characters a text may have that Rally
takes from another program, by the clipboard or a drag: plain text, HTML, RTF or a program's own form. @racket[#f] is any number. The other
program says how much there is, and all of it would go into this one's memory. A form that is counted in bytes may have four for each
character. What is left out is logged as a warning.}

@section{Which clipboard is in use}
@declare-exporting[rally/test rally/transfer]
@margin-note{Everything here may still change before the first stable release.}

@defproc[(clipboard? [v any/c]) boolean?]{Whether @racket[v] is a clipboard.}
@defproc[(memory-clipboard [content (or/c #f string? clip?) #f]) clipboard?]{A clipboard that keeps its clip in memory
and answers at once, for a program or a test that wants its own. The headless host has one.}
@defparam[current-clipboard c clipboard?]{The clipboard in use. At first it is the system's in a program with a window,
and one in memory in a program without, such as a headless test.}

@subsection{A clipboard of the program's own}
@declare-exporting[rally/transfer]
@margin-note{Everything here may still change before the first stable release.}

@deftogether[(@defproc[(clipboard [read (-> (listof clip-form/c) (-> (or/c #f clip-form/c) any/c any) any)] [write (-> clip? any)]
                                  [forms (-> (-> (listof clip-form/c) any) any)]) clipboard?]
              @defproc[(clipboard-read [c clipboard?]) procedure?]
              @defproc[(clipboard-write [c clipboard?]) procedure?]
              @defproc[(clipboard-forms [c clipboard?]) procedure?])]{A clipboard of the program's own, made of three procedures, none of which waits.
@racket[read] calls the procedure that it is given with the first of the wanted forms that the clipboard holds and the value, or with @racket[#f] twice;
@racket[write] sets the clip; @racket[forms] gives the procedure that it is given the forms that it holds, best first. Each calls once, at once or later.

One that passes everything on to the clipboard in use sees all that the program copies, from every control and every call of
@racket[set-clipboard!], and nothing that another program copies:
@racketblock[
(define copied (signal '()))
(define usual (current-clipboard))
(current-clipboard
 (clipboard (clipboard-read usual)
            (lambda (c)
              ((clipboard-write usual) c)
              (signal-update! copied (lambda (before) (cons c before))))
            (clipboard-forms usual)))]
Set it before the first window opens, or around @racket[run-application], so that every window's callbacks have it. A clip may be large, and may hold what
a person copied to use once, such as a password: keep few, and in memory.}
