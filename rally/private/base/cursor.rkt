#lang racket/base
;; The shapes the pointer can have (layer 0; rally #64), by their CSS names. An element says which it wants with
;; its #:cursor (tree/element.rkt), the root finds the one under the pointer (root-cursor), and each host shows
;; its system's own picture for it.
(require "contract.rkt")
(provide (contract-out [cursor/c flat-contract?]))

;; default: the arrow; text: the I-beam; pointer: the hand over a link; col-resize and row-resize: what is
;; dragged moves sideways, or up and down; grab and grabbing: a hand that can take hold, and one that has; none: no pointer
;; shows, as over a film (#493)
(define cursor/c
  (or/c 'default 'text 'pointer 'col-resize 'row-resize 'crosshair 'grab 'grabbing 'not-allowed 'none))
