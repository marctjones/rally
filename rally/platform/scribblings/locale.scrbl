#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base rally/platform/locale))
@(define ev (make-base-eval '(require rally/platform/locale)))

@title[#:tag "locale"]{Numbers, Dates and Plurals}
@defmodule[rally/platform/locale]

Numbers, dates and plurals the way the person writes them. The formatting is that of ICU, which
macOS, Windows 10 (1903 and later) and Linux desktops ship; what the person chose comes from their
system:

@tabular[#:sep @hspace[2] #:style 'boxed
  (list (list @bold{System} @bold{Where the person's choices are read})
        (list "macOS" "Language & Region: the region, the separators, the date formats, the first day of the week")
        (list "Windows" "Region: the format, the separators, the short and long date, the first day of the week; the display language for plurals")
        (list "Linux" "LC_ALL, LC_NUMERIC, LC_TIME, LC_MESSAGES, LANG and LANGUAGE"))]

A raised @racket[exn:fail:unsupported] says that ICU is not there, which on Linux means installing
the distribution's @tt{libicu} package.

@defparam[current-format-locale tag (or/c #f locale-tag?) #:value #f]{
The locale everything here works in. @racket[#f] is the person's own, with the changes they made to
it. A tag such as @racket["de-DE"] is that locale's standard formats and language, whatever this
computer is set to: for a document that is in a language of its own, and for tests. Racket's own
@racketidfont{current-locale}, which says how strings are compared, is another thing and has no
effect here.}

@defproc[(locale-tag? [v any/c]) boolean?]{
A BCP 47 language tag: @racket["de"], @racket["de-CH"], @racket["hi-IN-u-nu-deva"]. An underscore,
as in @racket["de_DE"], is not one.
@examples[#:eval ev (locale-tag? "pt-BR") (locale-tag? "pt_BR")]}

@section{Numbers}

@defproc[(format-number [n rational?]
                        [#:decimals decimals (or/c #f (integer-in 0 100)) #f]
                        [#:grouping? grouping? any/c #t])
         string?]{
@racket[n] with the locale's decimal and group separators and digits. Without @racket[decimals],
at most three decimals and none that are not needed; with it, exactly that many, rounded half to
even. A whole number of any size keeps every digit; other numbers are formatted as flonums are.
@racket[grouping?] as @racket[#f] leaves out the group separators, for a year or a port number.
@examples[#:eval ev
  (parameterize ([current-format-locale "de-DE"])
    (list (format-number 1234567.5) (format-number 2 #:decimals 2)))
  (parameterize ([current-format-locale "en-IN"])
    (format-number 1234567))]}

@defproc[(parse-number [text string?]) (or/c #f (and/c rational? exact?))]{
The number @racket[text] writes in the locale, exact, or @racket[#f]. Group separators may be left
out, but one that is there must be where the locale puts it, so that @racket["2.5"] typed by a
German is refused and not read as twenty-five. Spaces of any width count as the same space, and
@litchar{'} as @litchar{’}. Exponents, percent signs and currencies are not read.
@examples[#:eval ev
  (parameterize ([current-format-locale "de-DE"])
    (list (parse-number "1.234,5") (parse-number "2.5")))]}

@section{Dates}

@defproc[(format-date [d date?] [style date-style? 'medium]) string?]{
The day that @racket[d]'s year, month and day name, as long as @racket[style] says. The time of day
and the time zone of @racket[d] are not used. Today is @racket[(seconds->date (current-seconds))].
@examples[#:eval ev
  (define day (date 0 0 0 22 12 2026 0 0 #f 0))
  (parameterize ([current-format-locale "de-DE"])
    (list (format-date day 'short) (format-date day 'long)))
  (parameterize ([current-format-locale "en-US"])
    (list (format-date day) (format-date day 'full)))]}

@defproc[(format-time [d date?] [style date-style? 'short]) string?]{
The hour, the minute and the second of @racket[d], as long as @racket[style] says. The day is used only so that the
clock is that of @racket[d]; the time zone of @racket[d] is not used.
@examples[#:eval ev
  (define at (date 0 30 14 26 12 2026 0 0 #f 0))
  (parameterize ([current-format-locale "de-DE"]) (format-time at))
  (parameterize ([current-format-locale "en-US"]) (format-time at 'medium))]}

@defproc[(date-style? [v any/c]) boolean?]{
One of @racket['short], @racket['medium], @racket['long] and @racket['full].}

@defproc[(first-day-of-week) (integer-in 0 6)]{
The day a calendar's week begins on, counted as @racket[date-week-day] counts: 0 is Sunday.
@examples[#:eval ev
  (parameterize ([current-format-locale "de-DE"]) (first-day-of-week))]}

@section{Plurals}

@defproc[(plural [n rational?]
                 [one string?]
                 [other string?]
                 [#:zero zero (or/c #f string?) #f]
                 [#:two two (or/c #f string?) #f]
                 [#:few few (or/c #f string?) #f]
                 [#:many many (or/c #f string?) #f])
         string?]{
The form of a word that goes with @racket[n] by the rules of the language. A form that the language
asks for and that is not given is @racket[other]. The result is the word alone; write the number
with @racket[format-number].

The language is the person's, which is right for a program whose words are translated into it. A
program that speaks only one language says so with @racket[current-format-locale].
@examples[#:eval ev
  (parameterize ([current-format-locale "en"])
    (for/list ([n '(0 1 2)]) (plural n "file" "files")))
  (parameterize ([current-format-locale "pl"])
    (for/list ([n '(1 2 5)]) (plural n "plik" "plików" #:few "pliki")))]}

@defproc[(plural-category [n rational?]) plural-category?]{
Which of the forms @racket[n] takes, for words kept in a table of their own.
@examples[#:eval ev
  (parameterize ([current-format-locale "ar"])
    (map plural-category '(0 1 2 3 11 100)))]}

@defproc[(plural-category? [v any/c]) boolean?]{
One of @racket['zero], @racket['one], @racket['two], @racket['few], @racket['many] and
@racket['other].}

@section{Backends and tests}

A backend says what the person chose; the formatting is the same for all of them.

@defstruct*[locale-preferences ([numbers string?]
                                [dates string?]
                                [language string?]
                                [decimal (or/c #f string?)]
                                [group (or/c #f string?)]
                                [date-patterns (hash/c date-style? string?)]
                                [first-day (or/c #f (integer-in 0 6))])
            #:transparent]{
The locales that numbers and dates are written in, and the language of the program's words, each a
BCP 47 tag or an ICU locale id; the separators chosen in place of the locale's, or @racket[#f]; the
ICU date patterns chosen, by style; and the first day of the week, or @racket[#f] for the locale's.}

@defproc[(make-locale-backend [#:name name symbol?]
                              [#:preferences preferences (-> locale-preferences?)])
         locale-backend?]{
A backend that asks @racket[preferences] at each call.}

@defproc[(locale-backend? [v any/c]) boolean?]{Is @racket[v] a locale backend?}

@defproc[(locale-backend-name [backend locale-backend?]) symbol?]{The name the backend was made with.}

@defparam[current-locale-backend backend (or/c #f locale-backend?) #:value #f]{
The backend that is asked when @racket[current-format-locale] is @racket[#f]; @racket[#f] is the system's.}

@defproc[(system-locale-backend) locale-backend?]{
The backend of this computer's system. On macOS what it read holds for a second.}

@defproc[(make-test-locale-backend [#:formats formats string? "en-US"]
                                   [#:language language (or/c #f string?) #f]
                                   [#:decimal decimal (or/c #f string?) #f]
                                   [#:group group (or/c #f string?) #f]
                                   [#:date-patterns patterns (hash/c date-style? string?) (hash)]
                                   [#:first-day first-day (or/c #f (integer-in 0 6)) #f])
         locale-backend?]{
A backend that answers as told, so that a test does not depend on the computer it runs on.
@racket[language] as @racket[#f] is @racket[formats].
@examples[#:eval ev
  (parameterize ([current-locale-backend (make-test-locale-backend #:formats "en-US" #:decimal ",")])
    (format-number 2.5))]}
