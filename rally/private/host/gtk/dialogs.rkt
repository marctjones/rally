#lang racket/base
;; The system's file dialogs and alerts (layer 3, Linux only). The answer comes as an event.
(require ffi/unsafe ffi/unsafe/atomic "ffi.rkt" "../native/backend.rkt" "../native/callback.rkt" "loop.rkt" "gwin.rkt")
(provide choose-file! ask-choice!)

;; ---- file dialogs: GtkFileDialog (through the FileChooser portal where GTK uses portals) -----
;; One callback for every dialog; its user data is the dialog's number in `dialogs`.
(define dialogs (make-hasheqv))   ; n -> (list gw mode multiple? token dialog)
(define dialog-count 0)
;; A file's path as a string, or #f for one with no local path (on a phone or a network share GVfs
;; does not mount); f's reference is released.
(define (take-path! f)
  (define p (g_file_get_path f))
  (g_object_unref f)
  (cond [p (begin0 (path->string (cast p _pointer _path)) (g_free p))]
        [else (log-warning "rally gtk: a chosen file has no local path, so it is left out") #f]))
(define dialog-done
  (cb (lambda (src res n)
        (define d (hash-ref dialogs n #f))
        (hash-remove! dialogs n)
        (when d
          (define-values (gw mode multiple? token dialog) (apply values d))
          ;; whatever goes wrong in reading the answer, one is posted: the caller may be waiting on it
          (define paths
            (guarded '()
              (cond
                [multiple?
                 (define m (gtk_file_dialog_open_multiple_finish src res #f))
                 (if m
                     (begin0 (for*/list ([i (in-range (g_list_model_get_n_items m))]
                                         [p (in-value (take-path! (g_list_model_get_item m i)))] #:when p)
                               p)
                             (g_object_unref m))
                     '())]
                [else
                 (define f ((case mode [(save) gtk_file_dialog_save_finish] [(folder) gtk_file_dialog_select_folder_finish]
                                  [else gtk_file_dialog_open_finish])
                            src res #f))
                 (define p (and f (take-path! f)))
                 (if p (list p) '())])))
          (g_object_unref dialog)
          (post! (host-file-chosen gw token (and (pair? paths) paths)))))
      async-type))

(define (choose-file! gw mode title dir name filters multiple? _add-ending? token)
  (call-as-atomic
   (lambda ()
     (define d (gtk_file_dialog_new))
     (when title (gtk_file_dialog_set_title d title))
     (when dir (let ([f (g_file_new_for_path dir)]) (gtk_file_dialog_set_initial_folder d f) (g_object_unref f)))
     (when name (gtk_file_dialog_set_initial_name d name))
     (unless (null? filters)
       (define store (g_list_store_new (gtk_file_filter_get_type)))
       (for ([f (in-list filters)])
         (define ff (gtk_file_filter_new))
         (gtk_file_filter_set_name ff (car f))
         (for ([g (in-list (cadr f))]) (gtk_file_filter_add_pattern ff g))
         (g_list_store_append store ff)
         (g_object_unref ff))
       (gtk_file_dialog_set_filters d store)
       (g_object_unref store))
     (set! dialog-count (add1 dialog-count))
     (hash-set! dialogs dialog-count (list gw mode multiple? token d))
     ((case mode [(save) gtk_file_dialog_save] [(folder) gtk_file_dialog_select_folder] [else (if multiple? gtk_file_dialog_open_multiple gtk_file_dialog_open)])
      d (and gw (not (gwin-closed? gw)) (gwin-window gw)) #f dialog-done dialog-count))))

;; ---- alerts: GtkAlertDialog, modal on the window ----------------------------------------------
;; GNOME's alerts have no title, so `title` is not shown. No cancel button is set: Escape or closing
;; the alert dismisses it, choose_finish fails with GTK_DIALOG_ERROR_DISMISSED and returns -1, and the
;; driver gets #f, as backend.rkt's contract says.
(define alerts (make-hasheqv))   ; n -> (list gw token dialog cancellable)
(define alert-count 0)
(define alert-done
  (cb (lambda (src res n)
        (define a (hash-ref alerts n #f))
        (hash-remove! alerts n)
        (when a
          (define-values (gw token dialog cancellable) (apply values a))
          (define i (guarded -1 (gtk_alert_dialog_choose_finish src res #f)))
          (g_object_unref dialog)
          (g_object_unref cancellable)
          (post! (host-choice-made gw token (and (>= i 0) i)))))
      async-type))

;; -> a thunk that takes it away, on the interface thread: a cancelled alert ends as a dismissed one does
(define (ask-choice! gw message detail buttons default title token)
  (call-as-atomic
   (lambda ()
     (define d (gtk_alert_dialog_new "%s" message))
     (when detail (gtk_alert_dialog_set_detail d detail))
     (gtk_alert_dialog_set_buttons d (append buttons (list #f)))
     (when default (gtk_alert_dialog_set_default_button d default))
     (gtk_alert_dialog_set_modal d #t)
     (set! alert-count (add1 alert-count))
     (define n alert-count)
     (define cancellable (g_cancellable_new))
     (hash-set! alerts n (list gw token d cancellable))
     (gtk_alert_dialog_choose d (and gw (not (gwin-closed? gw)) (gwin-window gw)) cancellable alert-done n)
     (lambda ()
       (call-as-atomic
        (lambda () (when (hash-ref alerts n #f) (g_cancellable_cancel cancellable))))))))
