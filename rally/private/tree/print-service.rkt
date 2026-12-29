#lang racket/base
;; Printing as a host service (layer 1; docs/DESIGN.md §9 "Printing", rally #283). A program uses print.rkt.
;;
;;   (print-service print!)       print!: a window's handle, a title, pages (print-page.rkt), for-paper and done -> whether the
;;                                system's print dialog is on its way. If so, done is called once, later, on the interface thread:
;;                                #t when the pages went to a printer or a file, #f when the person or the system did not let them.
;;                                for-paper: #f, or width height -> the pages laid out anew for paper of that many points; for
;;                                the interface thread
;;   (pages-on pages for-paper w h)    what to print on the paper the person chose: pages, where they are for it, else for-paper's
;;   (page-turned page w h)       the page for a printer that keeps one way round for all paper of w by h, any unit: one that lies on its side where the paper stands, or
;;                                the other way, is turned a quarter, its upper edge at the paper's left; else the page itself (rally #621)
;;   (stand-in-print-service)     asks current-print-answer instead, title pages -> boolean, or a pair, the paper that somebody
;;                                chose and printed on; by default everybody cancels
;;   (page-paper page)            what paper the page is for: its name, as rally/platform/paper.rkt has them, or 'custom, and
;;                                whether it lies on its side, as two values
(require racket/contract/base "service.rkt" "../drawing/print-page.rkt" "../drawing/gfx.rkt" "../base/platform-lib.rkt")
(define pages/c (and/c (listof print-page?) pair?))
(provide
 (contract-out
  [struct print-service ([print! (-> any/c string? pages/c (or/c #f procedure?) (-> boolean? any) boolean?)])]
  [pages-on (-> pages/c (or/c #f procedure?) real? real? pages/c)]
  [current-print-answer (parameter/c (-> string? pages/c (or/c boolean? (cons/c (and/c rational? positive?) (and/c rational? positive?)))))]
  [stand-in-print-service (-> print-service?)]
  [page-turned (-> print-page? real? real? print-page?)]
  [page-paper (-> print-page? (values symbol? boolean?))]))

(struct print-service (print!) #:property prop:host-service #t)

(define current-print-answer (make-parameter (lambda (title pages) #f)))
(define (stand-in-print-service)
  (print-service (lambda (window title pages for-paper done)
                   (define answer ((current-print-answer) title pages))
                   (when (pair? answer) (pages-on pages for-paper (car answer) (cdr answer)))
                   (done (and answer #t))
                   #t)))

;; Printers and desktops round a paper's size, each in its own way, by less than two points. What for-paper gives that is no
;; pages, as when it failed, leaves those there are.
(define (pages-on pages for-paper w h)
  (define (near? a b) (< (abs (- a b)) 2))
  (cond [(or (not for-paper) (and (near? w (print-page-width (car pages))) (near? h (print-page-height (car pages))))) pages]
        [else (define anew (for-paper w h))
              (if (pages/c anew) anew pages)]))

(define (page-turned page w h)
  (define-values (page-w page-h) (values (print-page-width page) (print-page-height page)))
  (if (or (and (> page-w page-h) (< w h)) (and (< page-w page-h) (> w h)))
      (print-page page-h page-w (lambda (g) (call-with-transform g (/ page-w 2) (/ page-w 2) #:rotate -90 (lambda () ((print-page-draw page) g)))))
      page))
(define (page-paper page)
  (define-values (w h) (values (print-page-width page) (print-page-height page)))
  (values (paper-size-name (paper-size-from-points w h)) (> w h)))
