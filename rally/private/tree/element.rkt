#lang racket/base
;; Elements, all of them (layer 1; docs/DESIGN.md §4): the retained tree and its machinery. Rally's own
;; modules require this one; applications and extensions require element.rkt, which provides the
;; public part under contract. An element is one struct plus an immutable per-type descriptor (an
;; element-type), declared with define-element. Dispatch is a field reference; the descriptor lists
;; its properties and hooks, so tools can enumerate them.
;;
;;   (define-element name option ...)      defines name-type, name? and the constructor `name`
;;     #:properties     (properties [name default affect ... maybe #:inherits] ...)
;;     #:content   the property a first positional argument sets: (button "OK")
;;     #:intrinsic (el -> size)         natural size, side-effect free (cached by the layout)
;;     #:min-content (el -> width or #f)  the narrowest it can be without cutting anything, when that is
;;                                      less than its natural width (a text that wraps); #f, the default, when not
;;     #:layout    (el constraints -> size)      size under constraints; a panel lays out and places its children
;;     #:paint     (el g w h -> any)    draws at the element's origin, under its theme. What it drew is kept and
;;                                      drawn again while the element is unchanged (root/paint.rkt's display
;;                                      lists): it runs again once the element is marked for paint, its
;;                                      layout runs, or an ancestor's painter runs
;;     #:hit       (el x y -> boolean)  whether a point (element coordinates) is the element's
;;     #:on-event  (el ev -> boolean)   the type's own handling of a routed event; #t stops it
;;     #:cursor    (el x y -> cursor/c or #f)   the pointer's shape at a point (element coordinates); #f, the
;;                                      default, leaves it to the container. A #:cursor property comes first
;;     #:drag      (el x y -> drag or #f)   what a press at a point drags, once it moves (drag.rkt). A #:drag property comes first
;;     #:drop      (el -> drop-target or #f)   what may be dropped on it. A #:drop property comes first
;;     #:edits     (el -> hasheq)       the editing commands (action.rkt's edit/c) it takes, each with whether there
;;                                      is anything for it to do now: menus show Copy enabled by it. Its #:on-event
;;                                      handles the edit-event of each
;;     #:focusable? boolean or (el -> boolean)
;;     #:states    (el -> list)         more states for style rules (a checkbox's 'checked)
;;     #:role      its accessibility role (AccessKit's vocabulary), a symbol
;;     #:semantics (el -> semantics)    what the element means (semantics.rkt); without it, its role
;;                                      alone. A type that shows text or rows must give one
;;     #:merge-children?    #t: its children are not nodes of their own; their names and actions
;;                                      fold into the element's (a button's label and icon)
;;     #:exclude-children?  #t: its children are not nodes at all (decoration)
;;     #:rows       (el -> list of vnode)  the rows in view of a virtualised view (accessibility.rkt)
;;     #:row-texts  (el which -> row-texts or #f)   the texts of its rows, those out of view too: 'all, or the 'chosen (row-texts.rkt)
;;     #:active-row (el -> key, focus-in or #f)   the row that has the focus when the element has it; (focus-in other),
;;                                      when the keys move a row of another element, that one's active row
;;     #:pans       (el -> list of 'x and 'y)   the ways a finger scrolls it now; the scroll comes as wheel-events
;;     #:out-of-flow? #t: a panel gives it no room; its content shows above the tree (a popup)
;;     #:relayout-boundary? #t: its size does not follow its content, so a size change below it is
;;                                      laid out from it and climbs no further (docs/DESIGN.md §6). Or a procedure of el
;;                                      that says so, as it is laid out.
;;                                      Without it, an element laid out under tight constraints is one
;;     #:repaint-boundary?  #t: what it draws and its children are clipped to its bounds, whatever
;;                                      clip-children? says, so a paint change inside it damages nothing outside
;;                                      them: for an element that shows part of its content
;;     #:child-boundaries?  #t: it clips each child to that child's bounds (a split pane's panes)
;;     #:damage-differences? #t: marked for paint, it is repainted only where what it draws differs from
;;                                      what it drew last (docs/DESIGN.md §6 "Drawing"): for a painter that
;;                                      draws many parts, each in a clip of its own (a text's rows)
;;     #:paint-over (el g w h)         what it draws above its children, where #:paint is below them: a mark of where a
;;                                      drop would go, a ring. It runs when #:paint does
;;     #:outline   (el w h -> rect)     the box its look draws, inside its w x h bounds, which its shadow follows;
;;                                      without it, all of them. A button taller than its box gives the box
;;     #:overflow  (el -> px)           how far outside its bounds its painter draws, on every side, by its properties,
;;                                      states and style: damage and clips take that in, layout and hits do not
;;
;;     #:style-names (#:parts (knob) #:states (open) #:properties (needle))   what an element style for the type may name
;;                                      besides what every element has, for element-style's #:for (style.rkt). It is bound,
;;                                      as syntax, to name-style-names, which the module provides beside name. Also
;;                                      #:from other: all that the element style `other` may name
;;     #:keeps (key ...)    what of the person's own, kept in element-data under these keys (a caret, how far it is
;;                          scrolled), goes along when a view is made again from changed code (carry-state!). A procedure
;;                          among them is called with the old element and the new one after that
;;
;; define-element also registers the type under its name and the module that defines it, replacing
;; an earlier definition: element-types lists them. While a program is being developed
;; (current-live-redefinition?, reload.rkt; rally #151), the earlier one points to the one that replaces it, and every element
;; made of it is of the new type from then on.
;;
;;   (name #:prop value ... child ...)  a new element; an unknown keyword is an error naming the
;;                                       closest property; #f children are dropped
;;   (inputs type #:prop value ... child ...)   what an element would be made from, as a value: an
;;                                       element's rebuild compares it with the last one (rally #146)
;;   property  property-source                     a value, and which of the three sources gave it
;;   set-property!  clear-property!                    for element authors: an element's own change
;;   watch-properties!                                 runs a procedure after a change of an element's own properties
;;   run-callback!                                     calls what a callback property holds, through the invoker
;;   element-children  append-child!  remove-child!  element-ancestors  element-root
;;   add-state!  remove-state!  has-state?               'hover 'pressed 'focused 'focus-visible 'disabled 'checked ...
;;   carry-state!  own-signal!                           the person's state, from an element to the one made in its place
;;   element-made-at    where the program made it, or what it is in: a srcloc, or #f (rally #667)
;;   element-error      (element-error el raising): what raising raises for a wrong value says so
;;   mark-control!  element-control  control?           what control an element is, where one made it
;;   while-attached!                                     threads and subscriptions that live while el is in a root
;;   invalidate!                                         flags: 'measure 'arrange 'paint 'accessibility 'style
;;
;; Each element has a process-unique id, also its accessibility node id, and a key for the view
;; layer's matching. The tree belongs to the interface thread.
;;
;; This module is what the rest of Rally requires. The work is in element/, a module for each part of it, the lowest first:
;;   type.rkt       the descriptor, and the types there are         node.rkt      the struct, its place in the tree, its hooks
;;   base.rkt       lists of properties, and those of every element reading.rkt   a property's value, the context
;;   marks.rkt      flags, states, damage and clips                 attached.rkt  what lives while it is in a root
;;   writing.rkt    a property set, bound, watched                  carrying.rkt  the person's state, to a new element
;;   children.rkt   children put in and taken out                   define.rkt    define-element and its constructor
;;   inputs.rkt     what an element is made from, as a value        slots.rkt     what it was given, by the properties' numbers
(require (only-in "property.rkt" takes/c) "element/type.rkt" "element/node.rkt" "element/base.rkt" "element/reading.rkt" "element/marks.rkt" "element/attached.rkt"
         "element/slots.rkt" "element/writing.rkt" "element/carrying.rkt" "element/children.rkt" "element/define.rkt" "element/inputs.rkt")
(provide define-element properties define-properties define-constructor (struct-out element-type-struct) base-type element-types run-callback!
         current-live-redefinition? element-type-replaced? refresh-type! set-element-made-hook! carry-state! own-signal!
         element? element-id (rename-out [type-of element-type]) element-key set-element-key! element-parent element-children
         element-size element-bounds set-element-size! set-element-bounds! element-last-c set-element-last-c! element-other-size set-element-other-size!
         element-intrinsic set-element-intrinsic! element-min-content set-element-min-content! element-flags element-data element-datum element-states
         element-style-map element-locals (rename-out [set-style-map! set-element-style-map!])
         set-style! (struct-out resolved-style) make-resolved-style (rename-out [element-style element-resolved-style] [element-type element-own-type])
         element-host (rename-out [set-host! set-element-host!]) (struct-out tree-host) check-free!
         element-owner element-made-at element-error element-guarded? call-hook hook-failed hook-failed? element-within-reach? element-edge? mark-edge!
         while-attached! settle-life! link!
         type-property type-properties element-is?
         property set-property! clear-property! property-source watch-properties!
         slot-property slot-index slot-ref slot-values check-slots! call-with-slot-checks property-name-number
         append-child! insert-child! remove-child! set-children! replace-children! element-ancestors element-root
         element-absolute-bounds element-descendants entries-within
         add-state! remove-state! has-state? set-state! claim-press!
         invalidate! invalidate-subtree! clear-flag! flag?
         element-painted set-element-painted! (struct-out painted) painted-ops mark-repaint! mark-asked! damage!
         element-boundary? set-element-boundary?! element-clips? element-clip-rect set-element-clip-rect! element-damage-bounds element-clip-bounds cut-by-ancestors element-shown?
         mark-control! element-control control?
         element-focusable? element-visible? element-enabled? element-on-itself? element-off-because element-style-states (struct-out focus-in)
         make-element bind-property! check-bound-values? element-binding set-uncontrolled! fresh-element-id
         size/c takes/c element-constructor-of element-maker element-in-flow?
         (rename-out [make-inputs inputs]) checked-inputs inputs? (rename-out [inputs-type-now inputs-type]) inputs-key inputs-arguments inputs-children
         inputs-with-key same-inputs? inputs->element update-element! update-arguments! element-inputs)
