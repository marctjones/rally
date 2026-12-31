#lang racket/base
;; The GTK host's print dialog (layer 3, Linux only; rally #283): GtkPrintDialog, GTK 4.14's and later, given the pages as a PDF
;; file, which is made a page at a turn of the loop. With no print setup it shows the dialog and then prints, through the portal where GTK uses portals. Pages that can be
;; laid out anew wait for the dialog: it is shown first, for its print setup, and what fits the paper in it is printed after.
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
(define-gtk gtk_print_dialog_setup (_fun _pointer _pointer _pointer _pointer _intptr -> _void))
(define-gtk gtk_print_dialog_setup_finish (_fun _pointer _pointer _pointer -> _pointer))
(define-gtk gtk_print_setup_get_page_setup (_fun _pointer -> _pointer))
(define-gtk gtk_print_setup_unref (_fun _pointer -> _void))
(define-gtk gtk_page_setup_get_paper_width (_fun _pointer _int -> _double))    ; as the paper lies
(define-gtk gtk_page_setup_get_paper_height (_fun _pointer _int -> _double))
(define-gtk gtk_page_setup_new (_fun -> _pointer))
(define-gtk gtk_page_setup_set_paper_size (_fun _pointer _pointer -> _void))
(define-gtk gtk_page_setup_set_orientation (_fun _pointer _int -> _void))
(define-gtk gtk_paper_size_new (_fun _string/utf-8 -> _pointer))
(define-gtk gtk_paper_size_new_custom (_fun _string/utf-8 _string/utf-8 _double _double _int -> _pointer))
(define-gtk gtk_paper_size_free (_fun _pointer -> _void))
(define GTK_UNIT_POINTS 1)
(define GTK_PAGE_ORIENTATION_LANDSCAPE 1)

(define jobs (make-hasheqv))   ; number -> the procedure that takes the dialog and the result of what it was asked, until then
(define job-count 0)
(define answered
  (foreign-callback
   (lambda (dialog result n)
     (define take! (hash-ref jobs n))
     (hash-remove! jobs n)
     (take! dialog result))
   (callback-type (c-type "GAsyncReadyCallback" (_fun _pointer _pointer _intptr -> _void)) (void))))
(define (await! take!) (set! job-count (add1 job-count)) (hash-set! jobs job-count take!) job-count)

(define ((print-pages! post! widget-of) window title pages for-paper on-progress done)
  (define widget (widget-of window))
  (define (new-dialog)
    (define dialog (gtk_print_dialog_new))
    (gtk_print_dialog_set_title dialog title)
    (define setup (page-setup (car pages)))
    (gtk_print_dialog_set_page_setup dialog setup)
    (g_object_unref setup)
    dialog)
  ;; setup: a print setup that this lets go of, or #f: the dialog shows
  (define (print! dialog setup pages)
    (pdf-file-soon pages title later! on-progress
                   (lambda (file)
                     (cond [file (print-file! dialog setup file)]
                           [else (call-as-atomic (lambda () (when setup (gtk_print_setup_unref setup)) (g_object_unref dialog)))
                                 (done #f)]))))
  (define (later! thunk) (post! (host-call thunk)))
  (define (print-file! dialog setup file)
    (define (end! dialog result)
      (define printed? (guarded #f (gtk_print_dialog_print_file_finish dialog result #f)))
      (post! (host-call (lambda ()
                          (delete-directory/files file #:must-exist? #f)
                          (done printed?))))
      (g_object_unref dialog))
    (call-as-atomic
     (lambda ()
       (define f (g_file_new_for_path file))
       (gtk_print_dialog_print_file dialog (widget-of window) setup f #f answered (await! end!))
       (g_object_unref f)
       (when setup (gtk_print_setup_unref setup)))))
  (define (set-up! dialog)
    (define (take! dialog result)
      (define setup (guarded #f (gtk_print_dialog_setup_finish dialog result #f)))
      (define paper (and setup (gtk_print_setup_get_page_setup setup)))
      (define size (and paper (cons (gtk_page_setup_get_paper_width paper GTK_UNIT_POINTS) (gtk_page_setup_get_paper_height paper GTK_UNIT_POINTS))))
      (post! (host-call (lambda ()
                          (cond [setup (print! dialog setup (if size (pages-on pages for-paper (car size) (cdr size)) pages))]
                                [else (g_object_unref dialog)
                                      (done #f)])))))
    (call-as-atomic (lambda () (gtk_print_dialog_setup dialog widget #f answered (await! take!)))))
  (cond
    [(and widget (>= (gtk_get_minor_version) 14))
     (define dialog (call-as-atomic new-dialog))
     (if for-paper (set-up! dialog) (print! dialog #f pages))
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
