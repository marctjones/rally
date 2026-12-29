#lang racket/base
;; A page of paper as a value (layer 0; docs/DESIGN.md §9 "Printing", rally #283): its size and what is drawn on it. pages.rkt makes
;; pages of a tree, windows/print.rkt sends them to a printer, and here they become a PDF.
;;
;;   (print-page width height draw)     in points, 72 to the inch; draw takes a gfx on which a unit is a point
;;   (pages->pdf pages #:title "")      the bytes of a PDF with these pages, whose text is text
;;   (write-pdf-soon pages out later on-done #:title "" #:on-progress void) -> stop
;;                                      the same to a port, a page at each turn of the loop (rally #661), so that no more than a page's
;;                                      pictures are held. later: thunk -> has it called at a later turn. on-done: called with #f once the
;;                                      file is whole, or with what was raised. on-progress: how much is done, below 1, after each
;;                                      page. (stop) ends it, and nothing is called after that. windows/print.rkt has it for programs
;;   (start-xps)                        -> two procedures that write an XPS document, which is what Windows prints, a page at a time (rally
;;                                      #557): page -> the next bytes of its file, and title -> the last. The second is called once, also
;;                                      for a document that is given up
(require "../base/contract.rkt" "gfx.rkt" (submod "gfx.rkt" recording) "current-backend.rkt" "drawing-backend.rkt")
(define points/c (and/c rational? positive?))
(provide
 (contract-out
  [struct print-page ([width points/c] [height points/c] [draw (-> gfx? any)])]
  [pages->pdf (->* ((and/c (listof print-page?) pair?)) (#:title string?) bytes?)]
  [write-pdf-soon (->* ((and/c (listof print-page?) pair?) output-port? (-> (-> any) any) (-> any/c any)) (#:title string? #:on-progress (-> (real-in 0 1) any)) (-> void?))]
  [start-xps (-> (values (-> print-page? bytes?) (-> string? bytes?)))]))

(struct print-page (width height draw))

(define (record-page p)
  (define g (make-gfx (print-page-width p) (print-page-height p) 1))
  ((print-page-draw p) g)
  (pdf-page (print-page-width p) (print-page-height p) (recorded g)))
(define ((recording p)) (record-page p))
(define (pages->pdf pages #:title [title ""]) (pdf-bytes (current-drawing-backend) title (map recording pages)))
(define (write-pdf-soon pages out later on-done #:title [title ""] #:on-progress [on-progress void])
  (define-values (next! close!) (pdf-steps (current-drawing-backend) title (map recording pages) out))
  (define over? #f)
  (define (stop!) (unless over? (set! over? #t) (close!)))
  (define (turn!)
    (unless over?
      (define done (with-handlers ([(lambda (_) #t) (lambda (x) (stop!) (on-done x) #f)]) (next!)))
      (cond [(not done) (void)]
            [(= done 1) (stop!) (on-done #f)]
            [else (later turn!) (on-progress done)])))
  (later turn!)
  stop!)
(define (start-xps)
  (define-values (add! end!) ((drawing-backend-start-xps (current-drawing-backend))))
  (values (lambda (p) (add! (record-page p))) end!))
