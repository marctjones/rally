#lang racket/base
;; Printing (layer 8; docs/DESIGN.md §9 "Printing", rally #283): the system's own print dialog, over a window.
;;
;;   (print-pages! window pages #:title "" #:then void) -> whether a dialog is shown
;;       pages: (paginate view), or print-page values of the program's own. The program goes on while the person decides; then
;;       is called with #t when the pages were printed or saved, and #f when not. #:title names the job in the printer's queue.
;;       Where the system has no such dialog (GTK before 4.14) nothing happens, then is never called, and the answer is #f: the
;;       program can offer to save (pages->pdf pages).
;;   current-print-answer        for tests: what the headless host's dialog answers, title pages -> boolean; it cancels by default
(require "../base/contract.rkt" "../tree/service.rkt" "../tree/print-service.rkt" "window.rkt" "../drawing/print-page.rkt"
         (only-in "../host/native/driver.rkt" native-window-handle))
(provide
 current-print-answer
 (contract-out
  [print-pages! (->* ((and/c window? (not/c window-closed?)) (and/c (listof print-page?) pair?))
                     (#:title string? #:then (-> boolean? any))
                     boolean?)]))

(define (print-pages! window pages #:title [title ""] #:then [then void])
  (call-now
   (lambda ()
     (define service (host-service print-service?))
     (and service
          ((print-service-print! service) (native-window-handle window) title pages (host-callback then))))))
