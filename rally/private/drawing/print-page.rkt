#lang racket/base
;; A page of paper as a value (layer 0; docs/DESIGN.md §9 "Printing", rally #283): its size and what is drawn on it. pages.rkt makes
;; pages of a tree, windows/print.rkt sends them to a printer, and here they become a PDF.
;;
;;   (print-page width height draw)     in points, 72 to the inch; draw takes a gfx on which a unit is a point
;;   (marked-page width height draw parts)   the same for a page that knows what its parts are (page-structure.rkt): draw marks what it draws, and
;;                                      parts are those it draws something of, in the order they are read. Rally's own pages are such
;;   (page-as page width height draw)   another drawing of a page, with its parts
;;   (pages->pdf pages #:title "")      the bytes of a PDF with these pages, whose text is text
;;                                      #:title, #:author, #:subject, #:language, #:created and #:modified: what the PDF says of itself. One with marked pages
;;                                      among them tells a screen reader what is on them, and has a bookmark for each heading; any other page
;;                                      in it is a paragraph
;;   (write-pdf-soon pages out later on-done #:info (titled "") #:on-progress void) -> stop
;;                                      the same to a port, a page at each turn of the loop (rally #661), so that no more than a page's
;;                                      pictures are held. later: thunk -> has it called at a later turn. on-done: called with #f once the
;;                                      file is whole, or with what was raised. on-progress: how much is done, below 1, after each
;;                                      page. (stop) ends it, and nothing is called after that. windows/print.rkt has it for programs
;;   (start-xps)                        -> two procedures that write an XPS document, which is what Windows prints, a page at a time (rally
;;                                      #557): page -> the next bytes of its file, and title -> the last. The second is called once, also
;;                                      for a document that is given up
(require "../base/contract.rkt" "gfx.rkt" (submod "gfx.rkt" recording) "current-backend.rkt" "drawing-backend.rkt" "page-structure.rkt" (only-in racket/list append-map))
(define points/c (and/c rational? positive?))
(provide
 (contract-out
  [struct print-page ([width points/c] [height points/c] [draw (-> gfx? any)])]
  [struct (marked-page print-page) ([width points/c] [height points/c] [draw (-> gfx? any)] [parts (listof part?)])]
  [page-as (-> print-page? points/c points/c (-> gfx? any) print-page?)]
  [pages->pdf (->* ((and/c (listof print-page?) pair?))
                   (#:title string? #:author string? #:subject string? #:language string? #:created (or/c #f date?) #:modified (or/c #f date?)) bytes?)]
  [write-pdf-soon (->* ((and/c (listof print-page?) pair?) output-port? (-> (-> any) any) (-> any/c any)) (#:info document-info? #:on-progress (-> (real-in 0 1) any)) (-> void?))]
  [start-xps (-> (values (-> print-page? bytes?) (-> string? bytes?)))]))

(struct print-page (width height draw))
(struct marked-page print-page (parts))
(define (page-as p width height draw) (if (marked-page? p) (marked-page width height draw (marked-page-parts p)) (print-page width height draw)))

;; marking: what it is drawn with where a document has parts
(define (record-page p [marking #f])
  (define g (make-gfx (print-page-width p) (print-page-height p) 1 #:marking marking))
  ((print-page-draw p) g)
  (pdf-page (print-page-width p) (print-page-height p) (recorded g)))
;; -> the parts of all the pages, and a procedure for each that draws it
(define (drawn-with-parts pages)
  (cond
    [(ormap marked-page? pages)
     (define told (for/list ([p (in-list pages)]) (if (marked-page? p) p (as-paragraph p))))
     (values (append-map marked-page-parts told) (for/list ([p (in-list told)]) (lambda () (record-page p (make-marking)))))]
    [else (values '() (for/list ([p (in-list pages)]) (lambda () (record-page p))))]))
;; A page of a program's own drawing: nothing is known of it but its words.
(define (as-paragraph p)
  (define all (part 'P #f #f 1 1 #f #t #f))
  (marked-page (print-page-width p) (print-page-height p) (lambda (g) (draw-as! g all (lambda () ((print-page-draw p) g)))) (list all)))
(define (pages->pdf pages #:title [title ""] #:author [author ""] #:subject [subject ""] #:language [language ""] #:created [created #f] #:modified [modified #f])
  (define-values (parts drawn) (drawn-with-parts pages))
  (pdf-bytes (current-drawing-backend) (document-info title author subject language created modified) parts drawn))
(define (write-pdf-soon pages out later on-done #:info [info (titled "")] #:on-progress [on-progress void])
  (define-values (parts drawn) (drawn-with-parts pages))
  (define-values (next! close!) (pdf-steps (current-drawing-backend) info parts drawn out))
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
