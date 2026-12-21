#lang scribble/manual
@(require scribble/example
          (for-label racket/base racket/contract/base racket/draw
                     rally/signal rally/element rally/layout rally/input rally/item-source rally/root
                     rally/host/headless
                     rally/elements/text rally/elements/image rally/elements/button
                     rally/elements/text-field rally/elements/scroll-area rally/elements/split-pane
                     rally/elements/popup rally/elements/list-view rally/elements/signal-view
                     rally/controls/simple rally/controls/choice rally/controls/menu
                     rally/controls/icon-button rally/controls/toolbar rally/controls/tabs
                     rally/controls/tree))

@(define ev (make-base-eval))
@(ev '(require rally/signal rally/layout rally/elements/text rally/elements/button
               rally/controls/simple rally/host/headless rally/theme/default))

@title{Rally: a GUI framework for Racket}
@author{Marc Jones}

Rally draws a retained tree of elements through @racketmodname[racket/draw], so it runs wherever
@racketmodname[racket/draw] does. An application builds its interface once, from functions; the
interface changes because the @tech{signals} it reads change. Rally requires nothing of Rackmac.

This manual covers the parts of Rally that applications use. The library is young: these modules
are required by path within the @racket[rally] collection, and their names may still move before
a first release.

@section{Signals}
@defmodule[rally/signal]

A @deftech{signal} is a value that tells whatever depends on it when it changes. State is a
writable signal; a value derived from others is a @racket[computed] signal, which can be read but
not set. Elements read signals; actions write them. Data flows one way.

@defproc[(signal [v any/c] [#:name name (or/c #f symbol? string?) #f]) writable-signal?]{
A writable signal holding @racket[v].}

@defproc[(signal? [v any/c]) boolean?]{Whether @racket[v] is a signal, writable or computed.}
@defproc[(writable-signal? [v any/c]) boolean?]{Whether @racket[v] is a signal that
@racket[signal-set!] accepts.}
@defproc[(signal-ref [s signal?]) any/c]{The value of @racket[s] now. Inside @racket[computed],
reading a signal makes the computed signal depend on it.}
@defproc[(signal-set! [s writable-signal?] [v any/c]) any/c]{Stores @racket[v] and tells the
observers of @racket[s], unless @racket[v] is @racket[equal?] to the value it replaces.}
@defproc[(signal-update! [s writable-signal?] [f (-> any/c any/c)]) any/c]{Stores
@racket[(f (signal-ref s))].}
@defproc[(computed [thunk (-> any/c)]) signal?]{A read-only signal whose value is
@racket[(thunk)]. It depends on exactly the signals the last call read.}
@defproc[(signal-map [f procedure?] [s signal?] ...+) signal?]{A read-only signal of @racket[f]
applied to the values of the @racket[s]s.}
@defproc[(signal-observe! [s signal?] [f (-> any/c any/c)]) (-> void?)]{Calls @racket[f] with each
new value of @racket[s]; the result stops observing.}

@defform[(with-transaction body ...+)]{Runs the @racket[body]s so that observers see the signals
they change only once, after the last one, in a consistent state.}
@defproc[(call-with-transaction [thunk (-> any/c)]) any/c]{The procedure form of
@racket[with-transaction].}

@examples[#:eval ev
(define count (signal 0))
(define label (signal-map (lambda (n) (format "Pressed ~a times" n)) count))
(signal-update! count add1)
(signal-ref label)
(eval:error (signal-set! label "no"))]

@section{Elements and their properties}
@defmodule[rally/element]

Every element is made by a constructor that takes its @deftech{properties} as keyword arguments,
checked by each property's contract, and its children as positional arguments; @racket[#f]
children are dropped. An unknown keyword is an error that names the closest property.

A property's value comes from one of three sources, in order: the argument given to the
constructor, the theme's @deftech{element style} for the element, then the property's default.
A few properties (@racket[theme], @racket[direction], @racket[scale]) are inherited from the
element's context when none of the three gives one.

Most properties accept a signal in place of a value; the element then shows the signal's value as
it changes.

Every element accepts these properties:
@itemlist[
@item{Size: @racket[#:width], @racket[#:height], @racket[#:min-width], @racket[#:max-width],
      @racket[#:min-height], @racket[#:max-height], @racket[#:grow], @racket[#:align-self].}
@item{Grid placement: @racket[#:grid-row], @racket[#:grid-column], @racket[#:row-span],
      @racket[#:column-span].}
@item{State: @racket[#:enabled?], @racket[#:visible?].}
@item{Look: @racket[#:style] (the element style's name), @racket[#:style-class],
      @racket[#:theme], @racket[#:direction], @racket[#:look-from].}
@item{Accessibility: @racket[#:name], @racket[#:role].}
@item{Actions: @racket[#:keys], a hash from a key (a character or a symbol such as
      @racket['enter], or a list of modifiers then the key) to a thunk run when the element or one
      of its descendants has the focus and nothing nearer takes the key;
      @racket[#:context-menu], a thunk that returns a menu or @racket[#f]; @racket[#:tooltip].}
@item{@racket[#:key], a value that identifies the element among its siblings.}]

@defproc[(element? [v any/c]) boolean?]{Whether @racket[v] is an element.}

Applications respond to input only through actions. Defining a new kind of element, with its own
input handling, painting and layout, is done with @racket[define-element]; that interface is for
element authors and is described in the source of @filepath{element.rkt}.

@section{Layout}
@defmodule[rally/layout]

@defproc[(row [#:gap gap real? 0] [#:padding padding real? 0] [#:align align symbol? 'start]
              [child (or/c #f element?)] ...)
         element?]{Lays its children out left to right (right to left when the direction is
@racket['rtl]). Children with a @racket[#:grow] share the space left over in proportion. Accepts
every common property.}
@defproc[(column [#:gap gap real? 0] [#:padding padding real? 0] [#:align align symbol? 'start]
                 [child (or/c #f element?)] ...)
         element?]{Lays its children out top to bottom.}
@defproc[(grid [#:columns columns list?] [#:rows rows list?] [#:column-gap column-gap real? 0]
               [#:row-gap row-gap real? 0] [#:padding padding real? 0]
               [child (or/c #f element?)] ...)
         element?]{Places each child in the cell named by its @racket[#:grid-row] and
@racket[#:grid-column]. A track is a size in pixels (@racket[px]), @racket[auto] (its content's
size), or a share of what is left (@racket[fr]).}
@defproc[(fr [weight (and/c real? positive?)]) fr?]{A share of a grid's leftover space.}
@defproc[(fr? [v any/c]) boolean?]{}
@defproc[(fr-weight [f fr?]) (and/c real? positive?)]{}
@defproc[(px [n (and/c real? (not/c negative?))]) real?]{A track of @racket[n] pixels.}
@defthing[auto symbol?]{A track sized by its content.}
@defproc[(row? [v any/c]) boolean?]{}
@defproc[(column? [v any/c]) boolean?]{}
@defproc[(grid? [v any/c]) boolean?]{}

@section{Primitives}

Rally's elements are a small set of primitives; the controls in the next section are functions
that compose them.

@subsection{Text}
@defmodule[rally/elements/text]
@defproc[(text [content (or/c string? signal?)]) element?]{A line or paragraph of text, in the
element style's font and colour. Accepts every common property.}

@subsection{Images and drawing}
@defmodule[rally/elements/image]
@defproc[(image [picture (or/c symbol? (is-a?/c bitmap%))] [#:size size real? 16]) element?]{An
icon by name, or a bitmap. Decorative to assistive technology unless it has a @racket[#:name].}
@defproc[(canvas [draw (or/c #f (-> any/c real? real? hash? any))]
                 [#:on-pointer on-pointer (or/c #f (-> event? any)) #f]
                 [#:on-key on-key (or/c #f (-> key-event? any)) #f])
         element?]{Runs @racket[(draw g w h look)] to paint its box. With @racket[on-pointer], it
takes the pointer events over it, in its own coordinates; with @racket[on-key], it can take the
focus and receives its keys.}

@subsection{Buttons}
@defmodule[rally/elements/button]
@defproc[(button [#:action action (or/c #f (-> any)) #f]
                 [#:toggle? toggle? boolean? #f]
                 [#:checked? checked? (or/c boolean? signal?) #f]
                 [#:on-change on-change (or/c #f (-> boolean? any)) #f]
                 [content (or/c #f string? signal? element?)] ...)
         element?]{Something a person presses with a click, Space or Return. Its content is any
elements; a string, or a signal of one, becomes text in the button's look. A toggle reports its
new state through @racket[on-change]; given a signal for @racket[checked?] it shows the signal,
so the caller stores the change. @racket[action] runs on every activation.}

@subsection{Text fields}
@defmodule[rally/elements/text-field]
@defproc[(text-field [value (or/c string? signal?) ""]
                     [#:placeholder placeholder (or/c #f string?) #f]
                     [#:on-change on-change (or/c #f (-> string? any)) #f]
                     [#:on-enter on-enter (or/c #f (-> string? any)) #f])
         element?]{One line of editable text, with selection, the clipboard, undo and inline input
methods. Each edit is reported to @racket[on-change]; given a signal, the field shows the signal,
so the caller stores what is typed.}

@subsection{Scrolling}
@defmodule[rally/elements/scroll-area]
@defproc[(scroll-area [child element?]) element?]{Shows part of a larger child, scrolled by the
wheel, the keyboard and its scroll bars.}

@subsection{Split panes}
@defmodule[rally/elements/split-pane]
@defproc[(split-pane [#:orientation orientation (or/c 'horizontal 'vertical) 'horizontal]
                     [#:position position (or/c real? signal?) 0.5]
                     [#:on-change on-change (or/c #f (-> real? any)) #f]
                     [first element?] [second element?])
         element?]{Two panes with a divider a person can drag or move with the arrow keys.}

@subsection{Popups}
@defmodule[rally/elements/popup]
@defproc[(popup [#:open? open? (or/c boolean? signal?)]
                [#:on-dismiss on-dismiss (or/c #f (-> any)) #f]
                [#:placement placement symbol? 'below]
                [#:match-width? match-width? boolean? #f]
                [content element?])
         element?]{Shows @racket[content] above the window, beside the popup's parent, while
@racket[open?] is true. It takes no room in its parent. A click outside or Escape calls
@racket[on-dismiss]; the caller closes it by changing @racket[open?].}
@defproc[(popup? [v any/c]) boolean?]{}
@defproc[(popup-shown? [p popup?]) boolean?]{Whether the popup is on screen now.}
@defproc[(popup-content [p popup?]) (or/c #f element?)]{}

@subsection{Lists, trees and menus}
@defmodule[rally/elements/list-view]
@defproc[(list-view [#:source source item-source?]
                    [#:role role (or/c 'list 'tree 'menu 'tab-list 'list-box) 'list]
                    [#:selected selected any/c #f]
                    [#:expanded expanded any/c (hash)]
                    [#:on-select on-select (or/c #f (-> any/c any)) #f]
                    [#:on-activate on-activate (or/c #f (-> any/c any)) #f])
         element?]{Rows over an @tech{item source}, with a selection, keyboard navigation and
type-ahead. Only the rows on screen are made. The role picks the keyboard profile: a tree opens
and closes branches with Right and Left, a menu wraps and skips separators.}

@subsection{Item sources}
@defmodule[rally/item-source]
An @deftech{item source} says what the items are and how they nest; the view keeps which are open.
@defproc[(list-source [items (or/c list? vector?)]
                      [#:label label (-> any/c any/c) ~a]
                      [#:icon icon (-> any/c any/c) (const #f)]
                      [#:key key (-> any/c any/c) values]
                      [#:enabled? enabled? (-> any/c any/c) (const #t)]
                      [#:detail detail (-> any/c any/c) (const #f)]
                      [#:separator? separator? (or/c #f (-> any/c any/c)) #f])
         item-source?]{A flat source.}
@defproc[(tree-source [roots list?] [children (-> any/c list?)]
                      [#:label label (-> any/c any/c) ~a]
                      [#:icon icon (-> any/c any/c) (const #f)]
                      [#:key key (-> any/c any/c) values]
                      [#:leaf? leaf? (or/c #f (-> any/c any/c)) #f]
                      [#:enabled? enabled? (-> any/c any/c) (const #t)]
                      [#:detail detail (-> any/c any/c) (const #f)]
                      [#:separator? separator? (or/c #f (-> any/c any/c)) #f])
         item-source?]{A hierarchy. @racket[children] is asked only for open items, or, without
@racket[leaf?], to learn whether an item has any.}
@defproc[(item-source? [v any/c]) boolean?]{}

@subsection{Views of a signal}
@defmodule[rally/elements/signal-view]
@defproc[(signal-view [value signal?] [make (-> any/c element?)]
                      [#:keep? keep? boolean? #f]
                      [#:key key (or/c #f (-> any/c any/c)) #f])
         element?]{The only place the structure of an interface changes. Without @racket[key],
one child made by @racket[make] from the signal's value, made again when it changes; with
@racket[keep?], each child is kept by value, so switching back shows the same element. With
@racket[key], the value is a list and each item has an element, made once for its key and kept,
with its state, while the key stays; the elements form a column.}
@defproc[(signal-view? [v any/c]) boolean?]{}
@defproc[(signal-view-child [v signal-view?]) (or/c #f element?)]{The child shown now.}

@section{Controls}

Controls are functions over the primitives. Each accepts every keyword of the primitive it is
built on.

@subsection{Checkboxes}
@defmodule[rally/controls/simple]
@defproc[(checkbox [content (or/c string? element?)]) element?]{A toggle button with a check mark;
see @racket[button] for @racket[#:checked?] and @racket[#:on-change].}

@subsection{Choices}
@defmodule[rally/controls/choice]
@defproc[(choice [choices (listof string?)]
                 [#:selection selection (or/c exact-nonnegative-integer? signal?) 0]
                 [#:on-change on-change (or/c #f (-> exact-nonnegative-integer? any)) #f])
         element?]{A button that shows the chosen item and opens the choices in a popup. Up and
Down on the closed choice step through them.}
@defproc[(choice? [v any/c]) boolean?]{}
@defproc[(choice-open? [c choice?]) boolean?]{}
@defproc[(choice-selection [c choice?]) (or/c #f exact-nonnegative-integer?)]{}

@subsection{Menus}
@defmodule[rally/controls/menu]
@defproc[(menu [entries (listof (or/c menu-item? 'separator))]
               [#:on-close on-close (or/c #f (-> any)) #f])
         element?]{A menu, for @racket[#:context-menu] or a popup.}
@defproc[(menu-item [label string?] [action (-> any)]
                    [#:enabled? enabled? boolean? #t]
                    [#:shortcut shortcut (or/c #f string?) #f])
         menu-item?]{}
@defthing[menu-separator 'separator]{A line between groups of a menu.}

@subsection{Icon buttons}
@defmodule[rally/controls/icon-button]
@defproc[(icon-button [icon symbol?] [#:name name string?] [#:text caption (or/c #f string?) #f]
                      [#:toggle? toggle? boolean? #f])
         element?]{A subtle button showing an icon. An icon alone must have a name, which
assistive technology reads and which is its tooltip.}

@subsection{Toolbars}
@defmodule[rally/controls/toolbar]
@defproc[(toolbar [child (or/c #f element?)] ...) element?]{A band of controls, one stop in the
Tab order; the arrow keys move along it.}
@defproc[(toolbar-separator [#:orientation orientation (or/c 'vertical 'horizontal) 'vertical])
         element?]{}

@subsection{Tabs}
@defmodule[rally/controls/tabs]
@defproc[(tabs [entries (listof tab?)]
               [#:selected selected (or/c exact-nonnegative-integer? signal?) 0]
               [#:on-change on-change (or/c #f (-> exact-nonnegative-integer? any)) #f])
         element?]{A strip of labels over one page at a time. A page made from a thunk is made
the first time its tab is chosen, and kept.}
@defproc[(tab [label string?] [page (or/c element? (-> element?))]
              [#:icon icon (or/c #f symbol?) #f])
         tab?]{}

@subsection{Trees}
@defmodule[rally/controls/tree]
@defproc[(tree [roots list?] [children (-> any/c list?)]
               [#:label label (-> any/c any/c) ~a]
               [#:icon icon (-> any/c any/c) (const #f)]
               [#:leaf? leaf? (or/c #f (-> any/c any/c)) #f]
               [#:on-activate on-activate (or/c #f (-> any/c any)) #f])
         element?]{A @racket[list-view] with the @racket['tree] role over a
@racket[tree-source]. Right opens a branch and then enters it; Left closes it and then climbs.}

@section{Running an interface}

@subsection{Events}
@defmodule[rally/input]
A canvas's actions receive events as structs.
@defstruct*[pointer-event ([type symbol?] [x real?] [y real?] [button (or/c #f symbol?)]
                           [clicks exact-nonnegative-integer?] [mods (listof symbol?)]
                           [time real?])]{}
@defstruct*[wheel-event ([x real?] [y real?] [dx real?] [dy real?] [mods (listof symbol?)]
                         [time real?])]{}
@defstruct*[key-event ([type symbol?] [key (or/c char? symbol?)] [mods (listof symbol?)]
                       [time real?])]{}
@defproc[(event-type [e event?]) symbol?]{}
@defproc[(mod? [e event?] [m symbol?]) boolean?]{Whether modifier @racket[m] was held.}

@subsection{Roots}
@defmodule[rally/root]
A @deftech{root} owns one element tree in one surface: it runs frames, paints damage and routes
input. A host makes one per window.
@defproc[(make-root [el element?] [#:width width real? 400] [#:height height real? 300]
                    [#:scale scale real? 1] [#:theme theme any/c #f]
                    [#:request-frame request-frame (-> any) void])
         root?]{}
@defproc[(root-frame! [r root?]) (listof rect?)]{Restyles, lays out and finds what changed;
returns the damaged rectangles.}
@defproc[(root-focused [r root?]) (or/c #f element?)]{}

@subsection{The headless host}
@defmodule[rally/host/headless]
Runs a tree into a bitmap with no window, for tests.
@defproc[(make-headless [el element?] [#:width width real? 400] [#:height height real? 300]
                        [#:scale scale real? 1] [#:theme theme any/c #f])
         headless?]{}
@defproc[(headless-root [h headless?]) root?]{}
@defproc[(headless-click! [h headless?] [x real?] [y real?]) (listof rect?)]{A move, press and
release at @racket[x], @racket[y]; then a frame.}
@defproc[(headless-key! [h headless?] [key (or/c char? symbol?)]
                        [#:mods mods (listof symbol?) '()])
         any]{}

@examples[#:eval ev
(define on (signal #f))
(define box (checkbox "Wrap lines" #:checked? on #:on-change (lambda (v) (signal-set! on v))))
(define h (make-headless (column #:padding 8 box) #:theme light-theme))
(void (headless-click! h 20 16))
(signal-ref on)]
