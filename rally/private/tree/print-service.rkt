#lang racket/base
;; Printing as a host service (layer 1; docs/DESIGN.md §9 "Printing", rally #283). A program uses print.rkt.
;;
;;   (print-service print!)       print!: a window's handle, a title, pages (print-page.rkt), for-paper, on-progress and done -> whether the
;;                                system's print dialog is on its way. If so, done is called once, later, on the interface thread:
;;                                #t when the pages went to a printer or a file, #f when the person or the system did not let them.
;;                                for-paper: #f, or width height -> the pages laid out anew for paper of that many points; for
;;                                the interface thread
;;                                on-progress: how much of the pages is drawn, after each, 1 once all are
;;   (pages-on pages for-paper w h)    what to print on the paper the person chose: pages, where they are for it, else for-paper's
;;   (page-turned page w h)       the page for a printer that keeps one way round for all paper of w by h, any unit: one that lies on its side where the paper stands, or
;;                                the other way, is turned a quarter, its upper edge at the paper's left; else the page itself (rally #621)
;;   (stand-in-print-service)     asks current-print-answer instead, title pages -> boolean, or a pair, the paper that somebody
;;                                chose and printed on; by default everybody cancels
;;   (pdf-file-soon pages title post! on-progress then)    a file that only this person can read, with the pages as a PDF: made a page at a turn of the loop, between
;;                                which windows are drawn and hear the person (rally #661). then: called at a turn with its path, for then to delete,
;;                                or #f when it could not be made; what a page's drawing raised is raised at the next turn, for the loop to report. post!: queues a
;;                                thunk. The pages are drawn in the settings of whoever calls this
;;   (page-paper page)            what paper the page is for: its name, as rally/platform/paper.rkt has them, or 'custom, and
;;                                whether it lies on its side, as two values
(require racket/contract/base racket/file "service.rkt" "../drawing/print-page.rkt" (only-in "../drawing/page-structure.rkt" titled) "../drawing/gfx.rkt" "../base/platform-lib.rkt")
(define pages/c (and/c (listof print-page?) pair?))
(provide
 (contract-out
  [struct print-service ([print! (-> any/c string? pages/c (or/c #f procedure?) (-> (real-in 0 1) any) (-> boolean? any) boolean?)])]
  [pages-on (-> pages/c (or/c #f procedure?) real? real? pages/c)]
  [current-print-answer (parameter/c (-> string? pages/c (or/c boolean? (cons/c (and/c rational? positive?) (and/c rational? positive?)))))]
  [stand-in-print-service (-> print-service?)]
  [page-turned (-> print-page? real? real? print-page?)]
  [pdf-file-soon (-> pages/c string? (-> (-> any) any) (-> (real-in 0 1) any) (-> (or/c #f path?) any) void?)]
  [page-paper (-> print-page? (values symbol? boolean?))]))

(struct print-service (print!) #:property prop:host-service #t)

(define current-print-answer (make-parameter (lambda (title pages) #f)))
(define (stand-in-print-service)
  (print-service (lambda (window title pages for-paper on-progress done)
                   (define answer ((current-print-answer) title pages))
                   (when (pair? answer) (pages-on pages for-paper (car answer) (cdr answer)))
                   (when answer (on-progress 1))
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
      (page-as page page-h page-w (lambda (g) (call-with-transform g (/ page-w 2) (/ page-w 2) #:rotate -90 (lambda () ((print-page-draw page) g)))))
      page))
(define (pdf-file-soon pages title post! on-progress then)
  (define in-settings (host-callback (lambda (thunk) (thunk))))
  (define file (make-temporary-file "rally-print-~a.pdf"))
  ;; others on this computer can read the folder it is in, but not on Windows, where each person has their own
  (unless (eq? (system-type) 'windows) (file-or-directory-permissions file #o600))
  (define out (open-output-file file #:exists 'truncate))
  (define (delete!) (close-output-port out) (delete-directory/files file #:must-exist? #f))
  ;; a program that ends before the file is whole leaves nothing of it
  (define at-exit (plumber-add-flush! (current-plumber) (lambda (_) (stop!) (delete!))))
  (define stop!
    (write-pdf-soon pages out #:info (titled title) #:on-progress on-progress
                    (lambda (thunk) (post! (lambda () (in-settings thunk))))
                    (lambda (wrong)
                      (plumber-flush-handle-remove! at-exit)
                      (cond [wrong (delete!)
                                   (post! (lambda () (raise wrong)))
                                   (then #f)]
                            [else (close-output-port out)
                                  (on-progress 1)
                                  (then file)]))))
  (void))

(define (page-paper page)
  (define-values (w h) (values (print-page-width page) (print-page-height page)))
  (values (paper-size-name (paper-size-from-points w h)) (> w h)))
