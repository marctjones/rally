#lang racket/base
;; Rally: the GUI framework for Racket, with no dependency on Rackmac. Drawn through gfx.rkt over
;; racket/draw, so it runs on Cairo today and on any backend racket/draw gains.
;;
;;   gfx.rkt          the drawing layer: stateless fills, strokes, paths, images, clips, text
;;   theme.rkt        a theme: colours, fonts and metrics as one immutable value
;;   look.rkt         the shared state (cstate), metrics and parts every control draws
;;   field-model.rkt  the one-line text field's model, on a rackmac-text editor state
;;   The retained tree (the proving slice, design §5, §6, §12), required by path for now:
;;   geom.rkt, prop.rkt, element.rkt (define-element, properties), layout.rkt (stack, grid),
;;   style.rkt (control themes), input.rkt, root.rkt (frames, damage, routing, focus),
;;   host/headless.rkt, controls/ (label, button, checkbox), theme/default.rkt (light, dark)
;;   host/gui/main.rkt  the controls themselves, racket/gui canvases (host/gui/ is the only part that
;;                    requires racket/gui), and inline input-method composition
(require "gfx.rkt" "theme.rkt" "look.rkt" "field-model.rkt" "host/gui/main.rkt")
(provide (all-from-out "gfx.rkt" "theme.rkt" "look.rkt" "field-model.rkt" "host/gui/main.rkt"))
