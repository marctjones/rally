#lang racket/base
;; Printing (layer 8; docs/DESIGN.md §9 "Printing", rally #283): the system's own print dialog, over a window.
;;
;;   (print-pages! window pages #:for-paper #f #:title "" #:on-progress void #:then void) -> whether a dialog is shown
;;       pages: (paginate view), or print-page values of the program's own. The program goes on while the person decides; then
;;       is called with #t when the pages were printed or saved, and #f when not. #:title names the job in the printer's queue.
;;       #:on-progress: how much of the pages is drawn, after each, 1 once all are: on macOS and GTK before the dialog shows, on Windows after it.
;;       #:for-paper: width height -> the pages anew, for other paper that the person chose in the dialog, in points (rally #558).
;;       Where the system has no such dialog (GTK before 4.14) nothing happens, then is never called, and the answer is #f: the
;;       program can offer to save (pages->pdf pages).
;;   (pages->pdf-soon pages out on-done #:title "" and the rest that pages->pdf takes #:on-progress void #:on-problem raise) -> stop
;;       the PDF of the pages, written to a port a page at a turn of the loop, for many pages or pages of pictures (rally #661). on-problem
;;       is given what was raised, in place of on-done (rally #769)
;;   (paginate-text-soon document (page-setup) on-pages #:on-progress void #:on-problem raise and the keywords of paginate-text) -> stop
;;       the pages of a document (pages.rkt) without holding the interface thread: on-pages is given them once they are made, and
;;       on-progress, between two pieces of the work, how much is done, from 0 to 1. (stop) before then ends it, and on-pages is not called.
;;   current-print-answer        for tests: what the headless host's dialog answers, title pages -> boolean; it cancels by default
(require racket/contract/base "../tree/service.rkt" "../tree/print-service.rkt" "window.rkt" "../drawing/print-page.rkt" (only-in "../drawing/page-structure.rkt" document-info)
         "pages.rkt" "../base/text-lib.rkt" "../drawing/font.rkt" "../drawing/theme.rkt" "../theme/default.rkt" "../mechanisms/page-layout.rkt" "../tree/text-decoration.rkt" "../tree/floating.rkt"
         (only-in "../host/native/driver.rkt" native-window-handle))
(provide
 current-print-answer
 (contract-out
  [print-pages! (->* ((and/c window? (not/c window-closed?)) (and/c (listof print-page?) pair?))
                     (#:for-paper (or/c #f (-> real? real? (and/c (listof print-page?) pair?))) #:title string? #:on-progress (-> (real-in 0 1) any) #:then (-> boolean? any))
                     boolean?)]
  [pages->pdf-soon (->* ((and/c (listof print-page?) pair?) output-port? (-> any))
                        (#:title string? #:author string? #:subject string? #:language string? #:created (or/c #f date?) #:modified (or/c #f date?) #:on-progress (-> (real-in 0 1) any) #:on-problem (-> any/c any)) (-> void?))]
  [paginate-text-soon (->* (editor-state? page-setup? (-> (listof print-page?) any))
                           (#:on-progress (-> (real-in 0 1) any) #:on-problem (-> any/c any) #:font (or/c #f font?) #:line-spacing (>=/c 1) #:paragraph-space (or/c 'both 'larger)
                            #:decorations (or/c decoration-source/c (listof decoration-source/c)) #:floating (or/c #f (-> any/c (or/c #f floating?))) #:theme theme?)
                           (-> void?))]))

(define (print-pages! window pages #:for-paper [for-paper #f] #:title [title ""] #:on-progress [on-progress void] #:then [then void])
  (call-now
   (lambda ()
     (define service (host-service print-service?))
     (and service
          ((print-service-print! service) (native-window-handle window) title pages (and for-paper (host-callback for-paper)) (host-callback on-progress) (host-callback then))))))

;; A page at a time, each drawn when its turn comes: what it drew is let go of before the next one.
(define (pages->pdf-soon pages out on-done #:title [title ""] #:author [author ""] #:subject [subject ""] #:language [language ""] #:created [created #f] #:modified [modified #f]
                         #:on-progress [on-progress void] #:on-problem [on-problem raise])
  (write-pdf-soon pages out call-soon (lambda (wrong) (if wrong (on-problem wrong) (on-done)))
                  #:info (document-info title author subject language created modified) #:on-progress on-progress))

;; A few milliseconds of the work at a time, between which the host's loop paints and hears input (rally #630).
(define piece 6)   ; ms; the loop gives what is queued 8 of each turn
(define (paginate-text-soon document setup on-pages #:on-progress [on-progress void] #:on-problem [on-problem raise] #:font [font #f] #:line-spacing [spacing 1.25]
                            #:paragraph-space [space 'both] #:decorations [decorations '()] #:floating [floating #f] #:theme [theme light-theme])
  (define paging #f)     ; (cons go! close!), from the first piece on
  (define over? #f)
  (define (stop!)
    (unless over?
      (set! over? #t)
      (when paging ((cdr paging)))))
  (define (work!)
    (define end (+ (current-inexact-milliseconds) piece))
    (unless paging
      (set! paging (call-with-values (lambda () (text-paging document setup font spacing space decorations theme #:floating floating)) cons)))
    ((car paging) (lambda () (>= (current-inexact-milliseconds) end))))
  (define (next!)
    (unless over?
      (define-values (pages done) (with-handlers ([(lambda (_) #t) (lambda (x) (stop!) (on-problem x) (values #f 1))]) (work!)))
      (cond [over? (void)]
            [pages (stop!) (on-pages pages)]
            [else (call-soon next!) (on-progress done)])))
  (call-soon next!)
  stop!)
