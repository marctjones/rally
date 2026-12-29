#lang racket/base
;; A page of paper as a value (layer 0; docs/DESIGN.md §9 "Printing", rally #283): its size and what is drawn on it. pages.rkt makes
;; pages of a tree, windows/print.rkt sends them to a printer, and here they become a PDF.
;;
;;   (print-page width height draw)     in points, 72 to the inch; draw takes a gfx on which a unit is a point
;;   (pages->pdf pages #:title "")      the bytes of a PDF with these pages, whose text is text
;;   (record-page page)                 what is drawn on it, as data (a pdf-page), so that pages can be drawn one at a time
;;   (recorded->xps recorded title)     the bytes of an XPS document of such pages, which is what Windows prints (rally #557)
(require "../base/contract.rkt" "gfx.rkt" (submod "gfx.rkt" recording) "current-backend.rkt" "drawing-backend.rkt")
(define points/c (and/c rational? positive?))
(provide
 (contract-out
  [struct print-page ([width points/c] [height points/c] [draw (-> gfx? any)])]
  [pages->pdf (->* ((and/c (listof print-page?) pair?)) (#:title string?) bytes?)]
  [record-page (-> print-page? pdf-page?)]
  [recorded->xps (-> (and/c (listof pdf-page?) pair?) string? bytes?)]))

(struct print-page (width height draw))

(define (record-page p)
  (define g (make-gfx (print-page-width p) (print-page-height p) 1))
  ((print-page-draw p) g)
  (pdf-page (print-page-width p) (print-page-height p) (recorded g)))
(define (pages->pdf pages #:title [title ""]) ((drawing-backend-write-pdf (current-drawing-backend)) (map record-page pages) title))
(define (recorded->xps recorded title) ((drawing-backend-write-xps (current-drawing-backend)) recorded title))
