#lang scribble/manual
@(require "../../scribblings/constructor-entry.rkt"
          (for-label racket/base racket/contract/base (only-in pict standard-fish disk) (only-in pict/convert pict-convertible?)
                     (only-in plot/no-gui function surface3d plot3d-pict plot-legend-anchor plot-x-label plot-y-label renderer2d? nonrenderer?)
                     (only-in plot/utils treeof) rally rally/draw rally/editor rally/element rally/test
                     rally/rally-racket-draw/pict rally/rally-racket-draw/plot rally/rally-racket-draw/lang)
          scribble/example)
@(define ev (make-base-eval))
@(ev '(require rally rally/draw rally/editor rally/test (only-in pict standard-fish disk)
               (only-in plot/no-gui function surface3d plot3d-pict plot-x-label plot-y-label)
               rally/rally-racket-draw/pict rally/rally-racket-draw/plot rally/rally-racket-draw/lang))

@title{rally-racket-draw: picts, plots and coloured code}
@author{Marc Jones}

Racket's own libraries make pictures (@racketmodname[pict]), graphs (@racketmodname[plot/no-gui]) and tokens for the code of
each @hash-lang[] (@racketmodname[syntax-color/module-lexer]). These modules show them in Rally. None of them needs
@racketmodname[racket/gui #:indirect].

Everything here may still change. The package ships inside the @tt{rally} package for now, so its modules are required as below;
the paths will change when the repository splits into packages. @tt{rally} does not install what they need: a program that uses
them depends on @tt{pict-lib}, @tt{plot-lib} or @tt{syntax-color-lib} itself.

@section{Picts}
@defmodule[rally/rally-racket-draw/pict]

@constructor-entry[(rally/rally-racket-draw/pict pict-view) #:content (pict)
                   ([pict (or/c #f pict-convertible? (-> exact-positive-integer? exact-positive-integer? pict-convertible?) signal?)])
                   element?]{Shows a pict with as many pixels as the display has, in the middle of its box. The element is as large
as the pict unless it is given another size, and the pict is not scaled to fit.

A procedure makes the pict for the room there is: it is called with the element's width and height, and again when they
change. Give such an element a size, or @racket[#:grow].

Lines and text that the pict gives no colour take the element's foreground, so they can be read in a dark theme. Say with
@racket[#:name] what the pict shows; a screen reader passes over one without a name.}

@examples[#:eval ev #:label "A pict in a window's column:"
(define fish-window
  (make-headless (column #:padding 8 #:gap 8
                         (text "A fish:")
                         (pict-view (standard-fish 100 50 #:color "teal") #:name "A teal fish"))
                 #:width 160 #:height 100 #:theme light-theme))
(headless-paint-all! fish-window)
(headless-picture fish-window)]

@defproc[(inline-pict [pict pict-convertible?] [#:name name (or/c #f string?) #f] [#:key key any/c pict]) inline-view?]{A pict
in the text of a @racket[text-view], for @racket[replace-range] or @racket[virtual-text]. The view tells its elements apart by
their keys, so a pict that stands in one text twice needs a @racket[key] of its own for each place. Make the pict once, and
not in a source of decorations each time it is asked.}

@examples[#:eval ev #:label "A pict in place of a range:"
(define wheel (disk 14 #:color "teal"))
(define note-window
  (make-headless
   (text-view (text-document "A [disk] in a line.") #:grow 1
              #:decorations (decoration-set (list (replace-range 2 8 (inline-pict wheel #:name "a disk")))))
   #:width 200 #:height 40 #:theme light-theme))
(headless-paint-all! note-window)
(headless-picture note-window)]

@defproc[(pict->picture [pict pict-convertible?] [#:scale scale (and/c rational? (>/c 0)) 1] [#:color color color/c "black"])
         picture?]{The pict as a @racket[picture?], for whatever else takes one, such as @racket[draw-image!] or
@racket[write-picture]. It has @racket[scale] pixels to a unit. @racket[color] is for the lines and the text that the pict gives
no colour.}

@section{Plots}
@defmodule[rally/rally-racket-draw/plot]

@constructor-entry[(rally/rally-racket-draw/plot plot-view) #:content (plot)
                   ([plot (or/c (treeof (or/c renderer2d? nonrenderer?)) signal?)]) element?]{Draws a plot over its whole box, and again
when its size, the theme or one of its properties changes. The plot may be a @racket[signal]. The axes and the labels take
the element's foreground, and the ground is left clear. @racket[#:legend] says where the legend stands, as
@racket[plot-legend-anchor] does. Say with @racket[#:name] what the plot shows.

What this leaves out goes through @racket[pict-view]: the parameters of the plot library, or a plot in three dimensions. Set them
inside the procedure, which is called when the element is painted.}

@examples[#:eval ev #:label "A plot, and one with a parameter of its own:"
(define plot-window
  (make-headless (row #:gap 8
                      (plot-view (function sin -5 5) #:grow 1 #:x-label "Time" #:y-label "Height" #:name "A sine wave")
                      (pict-view (lambda (w h)
                                   (parameterize ([plot-x-label #f] [plot-y-label #f])
                                     (plot3d-pict (surface3d (lambda (x y) (* x y)) -1 1 -1 1) #:width w #:height h)))
                                 #:grow 1 #:name "A saddle"))
                 #:width 560 #:height 240 #:theme light-theme))
(headless-paint-all! plot-window)
(headless-picture plot-window)]

@section{Coloured code}
@defmodule[rally/rally-racket-draw/lang]

@defproc[(lang-source [#:style style-of (-> symbol? string? (or/c #f symbol? text-style?)) token-style]) decoration-source/c]{A
source of decorations for a @racket[text-view], which colours a module by the lexer that its own @hash-lang[] line names, as
DrRacket does. A text without such a line is read as Racket.

@racket[style-of] is called with a token's type and its text and answers with a style, or @racket[#f] to leave the token as it
is. The text is as the lexer gives it, which for some tokens is not all of it.

The source remembers the text it last coloured, so make one for each document. The document's views may share it. After an
edit it reads again only from a little before the change to where the old tokens hold again. The first time a view shows
the end of a long text, the source has to read everything before it, and the window waits while it does.

A lexer belongs to the language, so the source loads that language's reader from what is installed. When a lexer
fails, the text from there on stays plain until the next edit, and the failure is logged as a warning.}

@examples[#:eval ev #:label "A module, with one more word in the style of keywords:"
(define code "#lang racket/base\n;; Says hello.\n(define (greet name)\n  (string-append \"Hello, \" name))\n")
(define code-window
  (make-headless
   (text-view (text-document code) #:grow 1 #:font (text-style #:family 'code)
              #:decorations (lang-source #:style (lambda (type text)
                                                   (if (equal? text "define") 'keyword (token-style type text)))))
   #:width 320 #:height 110 #:theme light-theme))
(headless-paint-all! code-window)
(headless-picture code-window)]

@defproc[(token-style [type symbol?] [text string?]) (or/c #f symbol? text-style?)]{The styles used when none are given:
comments, strings and errors have their own, constants look as strings do, keyword arguments are @racket['keyword], and parentheses
are @racket['dim].}

@(close-eval ev)
