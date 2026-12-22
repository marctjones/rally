#lang scribble/manual
@; Included by rally.scrbl after "Gradients and shadows"
@(require (for-label racket/base racket/contract/base rally rally/editor rally/draw rally/element rally/test))

@title[#:tag "filters"]{Filters}
@declare-exporting[rally/draw]
@margin-note{Everything here may still change before the first stable release.}

A filter is a value that says what is done to the picture of an element and all that is in it, before that is laid on what is
behind. The property @racket[#:effects] of every element takes a list of them, or a name that a theme gives such a list
with the @racket[#:effects] of @racket[make-theme]:
@racketblock[(column #:effects (list (blur-filter 6) (fade-filter 0.6)) (text "Not yet"))]
@racket[blur-filter], @racket[saturate-filter], @racket[tint-filter] and @racket[fade-filter] change the picture, in the order given; then
@racket[shift-filter], @racket[scale-filter] and @racket[rotate-filter] move it, in theirs. Layout goes on as if there were none, so nothing makes
room. The pointer finds an element where it is drawn. A @racket[transition] that covers @racket['effects] takes one list to
another filter by filter; two lists that do not go alike pass through doing nothing. Drawn by Cairo, an element is faded and
moved, and neither blurred nor coloured.

@defproc[(blur-filter [sigma (and/c rational? (>=/c 0))]) blur-filter?]{Blurred, which spreads it over about three times @racket[sigma]
logical pixels on each side.}
@defproc[(saturate-filter [amount (and/c rational? (>=/c 0))]) saturate-filter?]{Its colours so many times as strong: 0 is grey, 1 as they are.}
@defproc[(tint-filter [color (or/c symbol? color/c)] [amount (real-in 0 1) 1]) tint-filter?]{A colour, or a theme's role for one, laid over
what is drawn, at @racket[amount] of its own opacity.}
@defproc[(fade-filter [opacity (real-in 0 1)]) fade-filter?]{As @racket[#:opacity], by which it is multiplied.}
@defproc[(shift-filter [x rational?] [y rational?]) shift-filter?]{Drawn so far to the right of its place and below it.}
@defproc[(scale-filter [x rational?] [y rational? x] [#:origin origin (cons/c rational? rational?) '(1/2 . 1/2)]) scale-filter?]{Drawn so many
times as wide and as high. The point that stays where it is, is given in parts of the element's width and height.}
@defproc[(rotate-filter [degrees rational?] [#:origin origin (cons/c rational? rational?) '(1/2 . 1/2)]) rotate-filter?]{Turned clockwise about
such a point.}
@deftogether[(@defproc[(filter-value? [v any/c]) boolean?]
              @defproc[(blur-filter? [v any/c]) boolean?]
              @defproc[(blur-filter-sigma [f blur-filter?]) (and/c rational? (>=/c 0))]
              @defproc[(saturate-filter? [v any/c]) boolean?]
              @defproc[(saturate-filter-amount [f saturate-filter?]) (and/c rational? (>=/c 0))]
              @defproc[(tint-filter? [v any/c]) boolean?]
              @defproc[(tint-filter-color [f tint-filter?]) (or/c symbol? color/c)]
              @defproc[(tint-filter-amount [f tint-filter?]) (real-in 0 1)]
              @defproc[(fade-filter? [v any/c]) boolean?]
              @defproc[(fade-filter-opacity [f fade-filter?]) (real-in 0 1)]
              @defproc[(shift-filter? [v any/c]) boolean?]
              @defproc[(shift-filter-x [f shift-filter?]) rational?]
              @defproc[(shift-filter-y [f shift-filter?]) rational?]
              @defproc[(scale-filter? [v any/c]) boolean?]
              @defproc[(scale-filter-x [f scale-filter?]) rational?]
              @defproc[(scale-filter-y [f scale-filter?]) rational?]
              @defproc[(scale-filter-origin [f scale-filter?]) (cons/c rational? rational?)]
              @defproc[(rotate-filter? [v any/c]) boolean?]
              @defproc[(rotate-filter-degrees [f rotate-filter?]) rational?]
              @defproc[(rotate-filter-origin [f rotate-filter?]) (cons/c rational? rational?)])]{Whether a value is a filter, or one of a kind, and
what it was made from.}

@section[#:tag "materials"]{Materials}
@margin-note{Everything here may still change before the first stable release.}

A material is a ground that lets through, blurred, what is behind it. An element style gives one where it gives a paint, as the
@racket[background], and a theme may name one among its @racket[#:effects]:
@racketblock[(theme-refine light-theme 'toolbar
               (element-style [background (material (list (blur-filter 24) (saturate-filter 1.6) (tint-filter 'surface 0.72))
                                                    #:fallback 'surface)]))]
It always says what is there instead, the @racket[#:fallback], for glass is not always to be had: not in high contrast, nor for a
person who asked the desktop for less transparency, nor drawn by Cairo, which cannot blur, nor in a window whose frames
took too long with glass in them (three in a row over 40 ms, which is logged). No program and no painter has to ask.

Glass is of what the window shows under the element, so the window paints the whole of it again when anything there changes, or
in the element itself. It is cheap over what is still, and dear over what scrolls. In an element that has @racket[#:effects] or
an @racket[#:opacity], glass lets through only what is drawn in that element. Text on glass is on any colour at all: a tint
strong enough to read it by is the theme's to choose, against black and against white. The default theme has glass behind
a dialog only, where there is no text on it.

@defproc[(material [source (or/c 'window 'sidebar 'menu 'popover 'hud 'titlebar (listof (or/c blur-filter? saturate-filter? tint-filter?)))]
                   [#:fallback fallback (or/c #f symbol? color/c gradient?)]) material?]{Glass made with filters, each kind once at
most: a blur, then a saturation, then a tint, in whatever order they are given. A fallback of @racket[#f] is nothing at all.

A name in place of the filters is the system's own glass, over what is behind the window, which only macOS has so far:
elsewhere it is the fallback. The system says how it looks and keeps text on it readable. It belongs in the window's own
content or in a popup that reaches past the window; anywhere else it would look like a hole in the window, so there too it is the
fallback. In the window its corners are square. The default theme has the element style @racket['sidebar] for a panel of
the program's own:
@racketblock[(row (column #:style 'sidebar #:width 200 _places) _document)]}
@deftogether[(@defproc[(material? [v any/c]) boolean?]
              @defproc[(material-source [m material?]) (or/c symbol? (listof filter-value?))]
              @defproc[(material-fallback [m material?]) (or/c #f symbol? color/c gradient?)]
              @defthing[system-materials (listof symbol?)])]{Whether a value is a material, what it was made from, and the names of
the system's.}
