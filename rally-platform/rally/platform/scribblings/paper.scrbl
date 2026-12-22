#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base rally/platform/paper))
@(define ev (make-base-eval '(require rally/platform/paper)))

@title[#:tag "paper"]{Paper Size}
@defmodule[rally/platform/paper]

The paper a new document or a print starts with, from the user's own settings. Sizes are in
PostScript points, 1/72 inch, portrait.

The print system is asked first, since that is where the user chose a paper: the default paper size of the printer
settings on macOS, the default printer's settings on Windows, and the @tt{media} option of CUPS' default printer on Linux.
Where it does not say:

@itemlist[
 @item{macOS: the region's country (System Settings, Language & Region), through CoreFoundation;
       a locale with no country goes by its measurement system.}
 @item{Windows: the region's paper size, @tt{LOCALE_IPAPERSIZE}.}
 @item{Linux: the locale's @tt{LC_PAPER} (glibc), then @filepath{/etc/papersize}, then the country
       of the locale named by @tt{LC_ALL}, @tt{LC_PAPER} or @tt{LANG}, then A4. A C or POSIX
       locale says nothing about the user, so it is skipped.}]

Where a country decides, it is Letter in the countries CLDR lists for it (the United States,
Canada, Mexico, the Philippines and some of Central and South America) and A4 elsewhere.

@defstruct*[paper-size ([name symbol?] [width real?] [height real?]) #:transparent]{
A size: @racket[name] is @racket['a4], @racket['letter], @racket['legal], @racket['a3],
@racket['a5] or @racket['custom].}

@defproc[(default-paper-size) paper-size?]{The user's paper size.
@examples[#:eval ev
  (parameterize ([current-paper-backend (make-test-paper-backend paper-letter)])
    (default-paper-size))]}

@deftogether[(@defthing[paper-a4 paper-size?] @defthing[paper-a3 paper-size?] @defthing[paper-a5 paper-size?]
              @defthing[paper-letter paper-size?] @defthing[paper-legal paper-size?]
              @defthing[known-paper-sizes (listof paper-size?)])]{The sizes this module names.}

@defproc[(paper-size-from-points [width (>/c 0)] [height (>/c 0)]) paper-size?]{
The known size within 2 points of @racket[width] by @racket[height], either way round, else a
@racket['custom] one. Two points allow for sizes given in whole millimetres.
@examples[#:eval ev (paper-size-from-points 612.3 790.9) (paper-size-from-points 400 400)]}

@defproc[(paper-size-by-name [name (or/c symbol? string?)]) (or/c #f paper-size?)]{
The known size called @racket[name], in any case, as @filepath{/etc/papersize} and CUPS spell it.
@examples[#:eval ev (paper-size-by-name "A4")]}

@defproc[(media-paper-size [name string?]) (or/c #f paper-size?)]{The size a print system means by @racket[name]: a plain
name, or one that ends in the size, as CUPS writes them.
@examples[#:eval ev (media-paper-size "na_letter_8.5x11in") (media-paper-size "auto")]}

@defproc[(country-paper-size [code string?]) paper-size?]{
Letter or A4 for an ISO 3166 country code. @examples[#:eval ev (country-paper-size "CA")]}

@section{Paper Backends}

@defproc[(paper-backend? [v any/c]) boolean?]{Recognizes a backend.}
@defproc[(make-paper-backend [#:name name symbol?] [#:default-paper-size get (-> paper-size?)])
         paper-backend?]{A backend from its procedure.}
@defproc[(paper-backend-name [b paper-backend?]) symbol?]{The backend's name.}
@defparam[current-paper-backend backend (or/c #f paper-backend?)]{
The backend in use; @racket[#f] means @racket[(system-paper-backend)].}
@defproc[(system-paper-backend) paper-backend?]{The backend for the running system, made once.}
@defproc[(make-test-paper-backend [size paper-size?]) paper-backend?]{A backend that answers
@racket[size].}
