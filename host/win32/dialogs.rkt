#lang racket/base
;; The Windows backend's dialogs (layer 3): open and save dialogs (comdlg32's GetOpenFileNameW and
;; GetSaveFileNameW, which show the Explorer-style dialog) and alerts (comctl32 6's
;; TaskDialogIndirect, which takes the buttons' own labels).
;;
;;   (run-file-dialog hwnd mode title directory name filters multiple?) -> (listof path-string) or #f
;;   (run-task-dialog hwnd message detail buttons default title) -> 0-based index or #f (dismissed)
;;   (task-dialog-available?) -> boolean
;;
;; Both are modal: they return when the person closes the dialog, and Windows runs its own message
;; loop meanwhile, so Rally's windows still get their messages (the backend's window procedure
;; queues them and repaints from the last frame) but Racket's threads wait. The backend therefore
;; runs them from its pump, never from inside a window procedure (rally tech-debt: modal dialogs
;; freeze Racket's threads).
;;
;; comctl32 6 needs an activation context naming it. A program's manifest usually gives one;
;; racket.exe's does not, so this makes one from comctl6.manifest (beside this module) and loads
;; comctl32 6 under it. Without it, alerts fall back to MessageBoxW,
;; whose buttons are Windows' own (OK, Cancel, Yes, No): the labels are lost, not the choice.
(require racket/string racket/runtime-path ffi/unsafe "ffi.rkt")
(define-runtime-path manifest "comctl6.manifest")
(provide run-file-dialog run-task-dialog task-dialog-available?)

;; ---- file dialogs -----------------------------------------------------------------------------------
(define max-units 32768)

;; "Markdown\0*.md;*.markdown\0\0"
(define (filter-string filters)
  (string-append (for/fold ([s ""]) ([f (in-list filters)])
                   (string-append s (car f) "\u0000" (string-join (cadr f) ";") "\u0000"))
                 "\u0000"))

;; The extension a save dialog adds when the person types none: the first filter's first glob's
(define (default-extension filters)
  (and (pair? filters) (pair? (cadr (car filters)))
       (let ([m (regexp-match #px"^\\*\\.([^.*;]+)$" (car (cadr (car filters))))]) (and m (cadr m)))))

;; units of p up to the next NUL, from unit i: (values string next-i)
(define (read-wide p i)
  (define s (wide-z->string (ptr-add p (* 2 i))))
  (values s (+ i (string-utf-16-length s) 1)))
(define (string-utf-16-length s) (for/sum ([c (in-string s)]) (if (> (char->integer c) #xFFFF) 2 1)))

(define (run-file-dialog hwnd mode title dir name filters multiple?)
  (define file (malloc (* 2 max-units) 'raw))
  (memset file 0 (* 2 max-units))
  (when name
    (define b (string->bytes/utf-16 name))
    (memcpy file b (min (bytes-length b) (* 2 (- max-units 1)))))
  (define owned (list file))
  (define (own! p) (when p (set! owned (cons p owned))) p)
  (define ofn
    (make-OPENFILENAMEW (ctype-sizeof _OPENFILENAMEW) hwnd #f
                        (if (null? filters) #f (own! (wide-string (filter-string filters)))) #f 0 1
                        file max-units #f 0
                        (and dir (own! (wide-string dir)))
                        (and title (own! (wide-string title)))
                        (bitwise-ior OFN_EXPLORER OFN_NOCHANGEDIR OFN_HIDEREADONLY OFN_PATHMUSTEXIST
                                     (if (eq? mode 'save) OFN_OVERWRITEPROMPT OFN_FILEMUSTEXIST)
                                     (if multiple? OFN_ALLOWMULTISELECT 0))
                        0 0
                        (let ([e (and (eq? mode 'save) (default-extension filters))]) (and e (own! (wide-string e))))
                        0 #f #f #f 0 0))
  (dynamic-wind
   void
   (lambda ()
     (define ok? (not (zero? ((if (eq? mode 'save) GetSaveFileNameW GetOpenFileNameW) ofn))))
     (cond
       [(not ok?)
        (define err (CommDlgExtendedError))
        (unless (zero? err) (log-warning "rally win32: file dialog failed: CommDlgExtendedError ~a" err))
        #f]
       [else
        ;; one file: its full path; several (multiple?): the folder, then each name, NUL-separated
        (define-values (first next) (read-wide file 0))
        (define rest (let loop ([i next] [acc '()])
                       (define-values (s j) (read-wide file i))
                       (if (string=? s "") (reverse acc) (loop j (cons s acc)))))
        (if (null? rest)
            (list first)
            (for/list ([n (in-list rest)]) (path->string (build-path first n))))]))
   (lambda () (for-each free owned))))

;; ---- alerts -----------------------------------------------------------------------------------------
(define _TaskDialogIndirect
  (_wfun _TASKDIALOGCONFIG-pointer (button : (_ptr o _int atomic-interior)) _pointer _pointer -> (hr : _HRESULT) -> (values hr button)))
(define INVALID_HANDLE_VALUE (cast -1 _intptr _pointer))

;; (cons activation-context TaskDialogIndirect) or #f, found once
(define task-dialog
  (let ([v 'unset])
    (lambda ()
      (when (eq? v 'unset)
        (set! v
              (with-handlers ([exn:fail? (lambda (e) (log-warning "rally win32: no task dialog: ~a" (exn-message e)) #f)])
                (define src (wide-string (path->string (simplify-path manifest))))
                (define actx (make-ACTCTXW (ctype-sizeof _ACTCTXW) 0 src 0 0 #f #f #f #f))
                (define h (CreateActCtxW actx))
                (define err (saved-errno))
                (free src)
                (cond
                  [(or (not h) (ptr-equal? h INVALID_HANDLE_VALUE))
                   (log-warning "rally win32: CreateActCtxW failed: ~a" err) #f]
                  [else
                   (define cookie (ActivateActCtx h))
                   (define lib (LoadLibraryW "comctl32.dll"))
                   (define proc (and lib (GetProcAddress lib "TaskDialogIndirect")))
                   (when cookie (DeactivateActCtx 0 cookie))
                   ;; the activation context stays for the process: every alert runs under it
                   (and proc (cons h (cast proc _pointer _TaskDialogIndirect)))]))))
      v)))
(define (task-dialog-available?) (and (task-dialog) #t))

(define (run-task-dialog hwnd message detail buttons default title)
  (define td (task-dialog))
  (if td (run-task-dialog* td hwnd message detail buttons default title) (run-message-box hwnd message detail buttons title)))

(define first-id 100)
(define (run-task-dialog* td hwnd message detail buttons default title)
  (define button-texts (map wide-string buttons))
  (define-values (msg det ttl) (values (wide-string message) (and detail (wide-string detail)) (and title (wide-string title))))
  (define strings (append button-texts (filter values (list msg det ttl))))
  (define bs (malloc (* (length buttons) (ctype-sizeof _TASKDIALOG_BUTTON)) 'raw))
  (for ([t (in-list button-texts)] [i (in-naturals)])
    (ptr-set! bs _TASKDIALOG_BUTTON i (make-TASKDIALOG_BUTTON (+ first-id i) t)))
  (define cfg
    (make-TASKDIALOGCONFIG (ctype-sizeof _TASKDIALOGCONFIG) hwnd #f
                           (bitwise-ior TDF_ALLOW_DIALOG_CANCELLATION TDF_POSITION_RELATIVE_TO_WINDOW) 0
                           ttl #f msg det
                           (length buttons) bs (if default (+ first-id default) 0)
                           0 #f 0 #f #f #f #f #f #f #f 0 0))
  (define cookie (ActivateActCtx (car td)))
  (define-values (hr button)
    (dynamic-wind void
                  (lambda () ((cdr td) cfg #f #f))
                  (lambda ()
                    (when cookie (DeactivateActCtx 0 cookie))
                    (free bs)
                    (for-each free strings))))
  (cond
    [(negative? hr) (log-warning "rally win32: TaskDialogIndirect failed: ~x" hr) #f]
    [(<= first-id button (+ first-id (length buttons) -1)) (- button first-id)]
    [else #f]))   ; IDCANCEL: Escape or the close box

;; MessageBoxW: OK, OK/Cancel or Yes/No/Cancel, by how many buttons; the labels are Windows'
(define (run-message-box hwnd message detail buttons title)
  (define n (length buttons))
  (define type (case n [(1) 0] [(2) 1] [else 3]))   ; MB_OK, MB_OKCANCEL, MB_YESNOCANCEL
  (define r (MessageBoxW hwnd (wide-string (if detail (string-append message "\n\n" detail) message) 'atomic-interior)
                        (wide-string (or title "") 'atomic-interior) type))
  ;; IDOK 1, IDCANCEL 2, IDYES 6, IDNO 7
  (case n
    [(1) (and (= r 1) 0)]
    [(2) (case r [(1) 0] [(2) 1] [else #f])]
    [else (case r [(6) 0] [(7) 1] [else #f])]))
