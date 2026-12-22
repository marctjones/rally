#lang racket/base
;; Rally: the GUI framework for Racket, with no dependency on Rackmac. Drawn through gfx.rkt.
;;
;;   gfx.rkt          the drawing layer: stateless fills, strokes, paths, images, clips, text
;;   paint.rkt        gradients and shadows, as values
;;   font.rkt         fonts, as values
;;   path.rkt         outlines, as values
;;   picture.rkt      pixels and their size, as a value
;;   color.rkt        colours, as values: "#AARRGGBB", compositing, accent shades, WCAG contrast
;;   fonts.rkt        the bundled Inter, registered for this process
;;   icon.rkt         Fluent UI System Icons (a subset, icons/fluent.rkt), drawn as paths
;;   theme.rkt        a theme: colours, fonts, type ramp, metrics and axes as one immutable value
;;   look.rkt         the shared state (cstate), metrics and parts every control draws
;;   field-model.rkt  the one-line text field's model, on a rally-text editor state
;;
;; The rest is required by path until the packages are split (rally #1):
;;   signal.rkt, action.rkt, semantics.rkt, invoker.rkt   state, what a person can do, what things mean,
;;                    and the one way an application's code is called
;;   element.rkt      element types and elements, for an element's author (private/element.rkt is Rally's own)
;;   subscribe.rkt    events heard for as long as a view is shown
;;   layout.rkt, elements/, controls/, theme/default.rkt, style.rkt, view.rkt   what a window is made of
;;   accessibility.rkt, input.rkt, root.rkt, host/headless.rkt   the tree as read, events, frames, tests
;;   host/window.rkt  windows, on the operating system's own host
(require "../gfx.rkt" "../color.rkt" "../font.rkt" "../path.rkt" "../picture.rkt" "../paint.rkt" "../icon.rkt" "../theme.rkt" "../look.rkt" "../field-model.rkt")
(provide (all-from-out "../gfx.rkt" "../color.rkt" "../font.rkt" "../path.rkt" "../picture.rkt" "../paint.rkt" "../icon.rkt" "../theme.rkt" "../look.rkt" "../field-model.rkt"))
