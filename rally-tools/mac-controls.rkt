#lang racket/base
;; What AppKit's own controls measure on this Mac, and how it draws a focus ring: what the theme's touches for macOS are compared with
;; (rally #437, docs/DESIGN.md §6, "One look, with touches of each system"). By hand, on a Mac; on GitHub's, a quick run of this file.
;; Prints sizes in points, colours as #RRGGBBAA, the ring's strength from a box's edge outwards in half points, and a picture
;; of the controls in both appearances, as base64 of a PNG. It opens no window.
(define (main)
  (define here (variable-reference->module-source (#%variable-reference)))
  (define-values (folder _name _dir?) (split-path here))
  (dynamic-require (build-path folder "mac-controls-appkit.rkt") #f))
(module+ main (when (eq? (system-type 'os) 'macosx) (main)))
