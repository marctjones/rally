#lang racket/base
;; A titled group of rows (docs/TEXT-ENGINE-DESIGN.md §8, "The chrome"), replacing racket/gui's
;; group-box-panel%, which draws the platform's box: a vertical-panel% (a layout panel, reused as
;; it is) whose first child is its title, a bold label-control%. The rows the caller adds follow it.
;; get-label answers the title, as group-box-panel%'s does.
(require racket/class racket/gui/base "../../look.rkt" "simple.rkt")
(provide group-panel%)

(define group-panel%
  (class vertical-panel%
    (init [(text label) ""])
    (define title text)
    (super-new)
    (new label-control% [parent this] [label title] [font control-bold-font])
    (define/override (get-label) title)))
