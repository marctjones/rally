#lang racket/base
;; The GTK host's print dialog (layer 3, Linux only; rally #283): GtkPrintDialog, GTK 4.14's and later, given the pages as a PDF
;; file. With no print setup it shows the dialog and then prints, through the portal where GTK uses portals.
;;
;;   (gtk-print-service post! widget-of)     post! queues a host event; widget-of: window -> its GtkWindow, or #f when closed
(require racket/file ffi/unsafe (only-in ffi/unsafe/atomic call-as-atomic) "ffi.rkt" "../native/callback.rkt" "../../tree/print-service.rkt" "../../drawing/print-page.rkt"
         (only-in "../native/backend.rkt" host-call))
(provide gtk-print-service)

(define-gtk gtk_print_dialog_new (_fun -> _pointer))
(define-gtk gtk_print_dialog_set_title (_fun _pointer _string/utf-8 -> _void))
(define-gtk gtk_print_dialog_set_page_setup (_fun _pointer _pointer -> _void))
(define-gtk gtk_print_dialog_print_file (_fun _pointer _pointer _pointer _pointer _pointer _pointer _intptr -> _void))
(define-gtk gtk_print_dialog_print_file_finish (_fun _pointer _pointer _pointer -> _bool))
(define-gtk gtk_page_setup_new (_fun -> _pointer))
(define-gtk gtk_page_setup_set_paper_size (_fun _pointer _pointer -> _void))
(define-gtk gtk_page_setup_set_orientation (_fun _pointer _int -> _void))
(define-gtk gtk_paper_size_new (_fun _string/utf-8 -> _pointer))
(define-gtk gtk_paper_size_new_custom (_fun _string/utf-8 _string/utf-8 _double _double _int -> _pointer))
(define-gtk gtk_paper_size_free (_fun _pointer -> _void))
(define GTK_UNIT_POINTS 1)
(define GTK_PAGE_ORIENTATION_LANDSCAPE 1)

(define jobs (make-hasheqv))   ; number -> the procedure its end calls with whether it was printed, until then
(define job-count 0)
(define job-done
  (foreign-callback
   (lambda (dialog result n)
     (define end (hash-ref jobs n))
     (hash-remove! jobs n)
     (end (guarded #f (gtk_print_dialog_print_file_finish dialog result #f)))
     (g_object_unref dialog))
   (callback-type (_fun _pointer _pointer _intptr -> _void) (void))))

(define ((print-pages! post! widget-of) window title pages done)
  (define widget (widget-of window))
  (cond
    [(and widget (>= (gtk_get_minor_version) 14))
     (define file (make-temporary-file "rally-print-~a.pdf"))
     (file-or-directory-permissions file #o600)       ; others on this computer can read the folder it is in
     (call-with-output-file file #:exists 'truncate (lambda (out) (write-bytes (pages->pdf pages #:title title) out)))
     (define (end printed?)
       (post! (host-call (lambda ()
                           (delete-directory/files file #:must-exist? #f)
                           (done printed?)))))
     (call-as-atomic
      (lambda ()
        (define dialog (gtk_print_dialog_new))
        (gtk_print_dialog_set_title dialog title)
        (define setup (page-setup (car pages)))
        (gtk_print_dialog_set_page_setup dialog setup)
        (g_object_unref setup)
        (set! job-count (add1 job-count))
        (hash-set! jobs job-count end)
        (define f (g_file_new_for_path file))
        (gtk_print_dialog_print_file dialog widget #f f #f job-done job-count)
        (g_object_unref f)))
     #t]
    [else #f]))

;; The paper of the page, for the dialog to start with. A size GTK knows goes by its name, so a printer finds its tray.
(define (page-setup page)
  (define-values (name landscape?) (page-paper page))
  (define-values (w h) (values (print-page-width page) (print-page-height page)))
  (define known (assq name '((a4 . "iso_a4") (a3 . "iso_a3") (a5 . "iso_a5") (letter . "na_letter") (legal . "na_legal"))))
  (define size
    (if known
        (gtk_paper_size_new (cdr known))
        (gtk_paper_size_new_custom "rally_custom" "Custom" (exact->inexact (min w h)) (exact->inexact (max w h)) GTK_UNIT_POINTS)))
  (define setup (gtk_page_setup_new))
  (gtk_page_setup_set_paper_size setup size)   ; a copy
  (gtk_paper_size_free size)
  (when landscape? (gtk_page_setup_set_orientation setup GTK_PAGE_ORIENTATION_LANDSCAPE))
  setup)

(define (gtk-print-service post! widget-of) (print-service (print-pages! post! widget-of)))
