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
;;   icon.rkt         Fluent UI System Icons (a subset, drawing/icons/fluent.rkt), drawn as paths
;;   theme.rkt        a theme: colours, fonts, type ramp, metrics and axes as one immutable value
;;   look.rkt         the shared state (cstate), metrics and parts every control draws
;;   line-editing.rkt  editing one line, on a rally-text editor state
;;
;; The rest of rally/private/ that a program gets from rally or rally/element:
;;   signal.rkt, action.rkt, semantics.rkt, invoker.rkt   state, what a person can do, what things mean,
;;                    and the one way an application's code is called
;;   element.rkt      element types and elements, for an element's author (tree/element.rkt is Rally's own)
;;   subscribe.rkt    events heard for as long as a view is shown
;;   layout.rkt, elements/, controls/, theme/default.rkt, style.rkt, view.rkt   what a window is made of
;;   accessibility.rkt, input.rkt, root.rkt, host/headless.rkt   the tree as read, events, frames, tests
;;   windows/window.rkt  windows, on the operating system's own host
(require "../drawing/gfx.rkt" "../drawing/color.rkt" "../drawing/font.rkt" "../drawing/path.rkt" "../drawing/picture.rkt" "../drawing/paint.rkt" "../drawing/icon.rkt" "../drawing/theme.rkt" "../drawing/look.rkt" "../mechanisms/line-editing.rkt")
(provide (all-from-out "../drawing/gfx.rkt" "../drawing/color.rkt" "../drawing/font.rkt" "../drawing/path.rkt" "../drawing/picture.rkt" "../drawing/paint.rkt" "../drawing/icon.rkt" "../drawing/theme.rkt" "../drawing/look.rkt" "../mechanisms/line-editing.rkt"))
