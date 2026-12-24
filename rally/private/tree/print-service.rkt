#lang racket/base
;; Printing as a host service (layer 1; docs/DESIGN.md §9 "Printing", rally #283). A program uses print.rkt.
;;
;;   (print-service print!)       print!: a window's handle, a title and pages (print-page.rkt), and done -> whether the system's
;;                                print dialog is on its way. If so, done is called once, later, on the interface thread:
;;                                #t when the pages went to a printer or a file, #f when the person or the system did not let them
;;   (stand-in-print-service)     asks current-print-answer instead, title pages -> boolean; by default everybody cancels
;;   (page-paper page)            what paper the page is for: its name, as rally-platform's paper.rkt has them, or 'custom, and
;;                                whether it lies on its side, as two values
(require racket/contract/base "service.rkt" "../drawing/print-page.rkt" "../base/platform-lib.rkt")
(define pages/c (and/c (listof print-page?) pair?))
(provide
 (contract-out
  [struct print-service ([print! (-> any/c string? pages/c (-> boolean? any) boolean?)])]
  [current-print-answer (parameter/c (-> string? pages/c boolean?))]
  [stand-in-print-service (-> print-service?)]
  [page-paper (-> print-page? (values symbol? boolean?))]))

(struct print-service (print!) #:property prop:host-service #t)

(define current-print-answer (make-parameter (lambda (title pages) #f)))
(define (stand-in-print-service)
  (print-service (lambda (window title pages done)
                   (done ((current-print-answer) title pages))
                   #t)))

(define (page-paper page)
  (define-values (w h) (values (print-page-width page) (print-page-height page)))
  (values (paper-size-name (paper-size-from-points w h)) (> w h)))
