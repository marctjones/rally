#lang racket/base
;; A page of paper as a value (layer 0; docs/DESIGN.md §9 "Printing", rally #283): its size and what is drawn on it. pages.rkt makes
;; pages of a tree, host/print.rkt sends them to a printer, and here they become a PDF.
;;
;;   (print-page width height draw)     in points, 72 to the inch; draw takes a gfx on which a unit is a point
;;   (pages->pdf pages #:title "")      the bytes of a PDF with these pages, whose text is text
(require racket/contract/base "gfx.rkt" (submod "gfx.rkt" recording) "private/current-backend.rkt" "private/drawing-backend.rkt")
(define points/c (and/c rational? positive?))
(provide
 (contract-out
  [struct print-page ([width points/c] [height points/c] [draw (-> gfx? any)])]
  [pages->pdf (->* ((and/c (listof print-page?) pair?)) (#:title string?) bytes?)]))

(struct print-page (width height draw))

(define (pages->pdf pages #:title [title ""])
  (define (as-pdf p)
    (define g (make-gfx (print-page-width p) (print-page-height p) 1))
    ((print-page-draw p) g)
    (pdf-page (print-page-width p) (print-page-height p) (recorded g)))
  ((drawing-backend-write-pdf (current-drawing-backend)) (map as-pdf pages) title))
