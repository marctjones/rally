#lang racket/base
;; The Windows backend's dialogs (layer 3): open and save dialogs (comdlg32's GetOpenFileNameW and
;; GetSaveFileNameW, which show the Explorer-style dialog), the folder dialog (the shell's
;; IFileOpenDialog, since comdlg32 has none; rally #250) and alerts (comctl32 6's TaskDialogIndirect, which
;; takes the buttons' own labels).
;;
;;   (file-dialog hwnd mode title directory name filters multiple? add-ending?) -> dialog
;;       its answer: (listof path-string), or #f when cancelled. To choose a folder ('folder), name and
;;       filters mean nothing
;;   (alert-dialog hwnd message detail buttons default title) -> dialog
;;       its answer: the 0-based index of the button, or #f when dismissed
;;   (open-dialog! d closed!)    shows d over hwnd (#f: over no window) and returns at once. closed! is
;;       called on another OS thread when the person has closed it, so it may only make foreign calls
;;   (dialog-answer! d)          after closed!, on Racket's OS thread, once: the answer; frees d's memory
;;   (dismiss-dialog! d)         on Racket's OS thread, after open-dialog!: takes d away, or keeps it from staying when it does not show
;;       yet. closed! comes as ever, and the answer is #f
;;   (make-dialog show! read owned #:over hwnd)   another dialog; hwnd is needed for one that may be taken away: show! runs on its OS thread and makes foreign calls only; read makes
;;       the answer of what it returned; owned is raw memory, freed after
;;   (task-dialog-available?) -> boolean
;;
;; Windows' dialogs are modal: the call returns when the person closes the dialog. So each gets an OS
;; thread of its own (ffi/unsafe/os-thread) and Racket's threads, all on the main one, go on (rally #100).
;; A window and the dialog over it may belong to different threads: Windows disables the window
;; meanwhile, as on one. A dialog is made in three steps, since the OS thread may run no Racket code
;; to speak of: everything the call reads is made before, in memory that does not move; the OS thread
;; makes only foreign calls; the answer is read after.
;;
;; comctl32 6 needs an activation context naming it. A program's manifest usually gives one;
;; racket.exe's does not, so this makes one from comctl6.manifest (beside this module) and loads
;; comctl32 6 under it. Without it, alerts fall back to MessageBoxW,
;; whose buttons are Windows' own (OK, Cancel, Yes, No): the labels are lost, not the choice.
(require (rename-in racket/contract/base [-> c:->]) racket/string racket/runtime-path ffi/unsafe ffi/unsafe/os-thread "ffi.rkt" "com.rkt" "../native/save-name.rkt")
(define-runtime-path manifest "comctl6.manifest")
(provide (contract-out
          [dialog? (c:-> any/c boolean?)]
          [make-dialog (->* (procedure? (c:-> any/c any/c) (listof any/c)) (#:over any/c) dialog?)]   ; print.rkt's; show! is flat, as below
          [file-dialog (c:-> any/c (or/c 'open 'save 'folder) (or/c #f string?) (or/c #f string?) (or/c #f string?)
                             (listof (list/c string? (listof string?))) boolean? boolean? dialog?)]
          [alert-dialog (c:-> any/c string? (or/c #f string?) (and/c (listof string?) pair?)
                              (or/c #f exact-nonnegative-integer?) (or/c #f string?) dialog?)]
          [open-dialog! (c:-> dialog? procedure? void?)]   ; flat: a wrapper would run on the OS thread
          [dialog-answer! (c:-> dialog? any/c)]
          [dismiss-dialog! (c:-> dialog? any)]
          [task-dialog-available? (c:-> boolean?)]))

;; show!: on the dialog's OS thread, foreign calls only, gives a raw result; read: of that result, the
;; answer; owned: raw memory to free after; closed: an OS semaphore, posted once result is set
;; thread: a box: 'new, then Windows' number for that OS thread, once it can be sent messages, then 'over; or 'quit, when it was to go
;; before it had begun. dismissed? and disabled, the window that the dialog keeps from input, or #f: Racket's OS thread's own
(struct dialog (show! read owned over closed [result #:mutable] thread [dismissed? #:mutable] [disabled #:mutable]) #:authentic)
(define (make-dialog show! read owned #:over [over #f]) (dialog show! read owned over (make-os-semaphore) #f (box 'new) #f #f))
;; Two OS threads change the box. box-cas! may fail with nobody else at it
(define (change! bx from to) (or (box-cas! bx from to) (and (eqv? (unbox bx) from) (change! bx from to))))

(define (open-dialog! d closed!)
  (define over (dialog-over d))
  (set-dialog-disabled! d (and over (not (zero? (IsWindowEnabled over))) over))
  (call-in-os-thread
   (lambda ()
     (define number (GetCurrentThreadId))
     (PeekMessageW (make-MSG #f 0 0 0 0 (make-POINT 0 0)) #f 0 0 PM_NOREMOVE)      ; a thread has a queue for messages once it has looked at it
     ;; a modal loop ends when it finds this message, also one that comes before the loop has begun
     (unless (change! (dialog-thread d) 'new number) (PostQuitMessage 0))
     ;; a thread starts with the process's awareness, which racket.exe's manifest may have chosen
     (SetThreadDpiAwarenessContext DPI_AWARENESS_CONTEXT_PER_MONITOR_AWARE_V2)
     (define com (CoInitializeEx #f COINIT_APARTMENTTHREADED))   ; the file dialogs are the shell's
     (set-dialog-result! d ((dialog-show! d)))
     (change! (dialog-thread d) number 'over)
     (unless (negative? com) (CoUninitialize))
     (os-semaphore-post (dialog-closed d))
     (closed!)))
  (void))

(define (dialog-answer! d)
  (os-semaphore-wait (dialog-closed d))   ; posted already: what makes the other thread's writes seen here
  ;; one that ended by WM_QUIT leaves its window without input
  (when (and (dialog-dismissed? d) (dialog-disabled d)) (EnableWindow (dialog-disabled d) 1))
  (begin0 (and (not (dialog-dismissed? d)) ((dialog-read d) (dialog-result d)))
          (for-each free (dialog-owned d))))

(define (dismiss-dialog! d)
  (set-dialog-dismissed?! d #t)
  (unless (change! (dialog-thread d) 'new 'quit)
    (define number (unbox (dialog-thread d)))
    (when (number? number)
      ;; by its close box where it shows, so that its window has the input again before it goes. Where it doesn't, the second ends it,
      ;; which one that has closed doesn't read
      (define window (shown-dialog number))
      (when window (PostMessageW window WM_CLOSE 0 0))
      (PostThreadMessageW number WM_QUIT 0 0)))
  (void))

;; As Microsoft's documentation writes one
(define (hresult-text hr) (string-append "0x" (string-upcase (number->string (bitwise-and hr #xFFFFFFFF) 16))))

;; ---- file dialogs -----------------------------------------------------------------------------------
(define max-units 32768)

;; "Markdown\0*.md;*.markdown\0\0"
(define (filter-string filters)
  (string-append (for/fold ([s ""]) ([f (in-list filters)])
                   (string-append s (car f) "\u0000" (string-join (cadr f) ";") "\u0000"))
                 "\u0000"))

;; units of p up to the next NUL, from unit i: (values string next-i)
(define (read-wide p i)
  (define s (wide-z->string (ptr-add p (* 2 i))))
  (values s (+ i (string-utf-16-length s) 1)))
(define (string-utf-16-length s) (for/sum ([c (in-string s)]) (if (> (char->integer c) #xFFFF) 2 1)))

(define (file-dialog hwnd mode title dir name filters multiple? add-ending?)
  (if (eq? mode 'folder)
      (folder-dialog hwnd title dir multiple?)
      (open-or-save-dialog hwnd mode title dir name filters multiple? add-ending?)))

(define (open-or-save-dialog hwnd mode title dir name filters multiple? add-ending?)
  (define file (malloc (* 2 max-units) 'raw))
  (memset file 0 (* 2 max-units))
  (when name
    (define b (string->bytes/utf-16 name))
    (memcpy file b (min (bytes-length b) (* 2 (- max-units 1)))))
  (define owned (list file))
  (define (own! p) (when p (set! owned (cons p owned))) p)
  ;; what a save dialog adds when the person types none, or that of the other filter they choose
  (define ending (and (eq? mode 'save) (save-ending name filters)))
  (define ofn
    (make-OPENFILENAMEW (ctype-sizeof _OPENFILENAMEW) hwnd #f
                        (if (null? filters) #f (own! (wide-string (filter-string filters)))) #f 0 (add1 (or (filter-with-ending ending filters) 0))
                        file max-units #f 0
                        (and dir (own! (wide-string dir)))
                        (and title (own! (wide-string title)))
                        (bitwise-ior OFN_EXPLORER OFN_NOCHANGEDIR OFN_HIDEREADONLY OFN_PATHMUSTEXIST
                                     (if (eq? mode 'save) OFN_OVERWRITEPROMPT OFN_FILEMUSTEXIST)
                                     (if multiple? OFN_ALLOWMULTISELECT 0))
                        0 0
                        (and ending add-ending? (own! (wide-string ending)))
                        0 #f #f #f 0 0))
  (define show (if (eq? mode 'save) GetSaveFileNameW GetOpenFileNameW))
  ;; result: #t, or the thread's own error code, 0 for cancelled
  (make-dialog
   (lambda () (if (zero? (show ofn)) (CommDlgExtendedError) #t))
   (lambda (result)
     (cond
       [(not (eq? result #t))
        (define err result)
        (unless (zero? err) (log-warning "rally win32: file dialog failed: CommDlgExtendedError ~a" err))
        #f]
       [else
        ;; one file: its full path; several (multiple?): the folder, then each name, NUL-separated
        (define-values (first next) (read-wide file 0))
        (define rest (let loop ([i next] [acc '()])      ; after the one name comes what Windows left there
                       (define-values (s j) (read-wide file i))
                       (if (or (not multiple?) (string=? s "")) (reverse acc) (loop j (cons s acc)))))
        (if (null? rest)
            (list first)
            (for/list ([n (in-list rest)]) (path->string (build-path first n))))]))
   owned))

;; ---- the folder dialog --------------------------------------------------------------------------------
(define CLSID_FileOpenDialog (guid "DC1C5A9C-E88A-4DDE-A5A1-60F82A20AEF7"))
(define IID_IFileOpenDialog (guid "D57C7288-D4AD-4768-BE02-9D969532D960"))
(define IID_IShellItem (guid "43826D1E-E718-42EE-BC55-A1E261C37BFE"))
;; IFileOpenDialog's methods, IShellItemArray's and IShellItem's, by their places in shobjidl_core.h
(define dialog-show (com-method 3 'IFileOpenDialog::Show _HWND))
(define dialog-set-options! (com-method 9 'IFileOpenDialog::SetOptions _DWORD))
(define dialog-options (com-method 10 'IFileOpenDialog::GetOptions _pointer))
(define dialog-set-folder! (com-method 12 'IFileOpenDialog::SetFolder _pointer))
(define dialog-set-title! (com-method 17 'IFileOpenDialog::SetTitle _pointer))
(define dialog-results (com-method 27 'IFileOpenDialog::GetResults _pointer))
(define items-count (com-method 7 'IShellItemArray::GetCount _pointer))
(define items-at (com-method 8 'IShellItemArray::GetItemAt _DWORD _pointer))
(define item-display-name (com-method 5 'IShellItem::GetDisplayName _uint32 _pointer))
(define FOS_NOCHANGEDIR #x8) (define FOS_PICKFOLDERS #x20) (define FOS_FORCEFILESYSTEM #x40)
(define FOS_ALLOWMULTISELECT #x200) (define FOS_PATHMUSTEXIST #x800)
(define SIGDN_FILESYSPATH #x80058000)
(define cancelled-hresult (- #x800704C7 #x100000000))   ; as an HRESULT

(define (folder-dialog hwnd title dir multiple?)
  (define out (malloc _pointer 'raw))   ; where each call leaves its answer
  (define title* (and title (wide-string title)))
  ;; the shell reads no forward slashes
  (define dir* (and dir (wide-string (string-replace dir "/" "\\"))))
  (define options (bitwise-ior FOS_PICKFOLDERS FOS_FORCEFILESYSTEM FOS_NOCHANGEDIR FOS_PATHMUSTEXIST
                               (if multiple? FOS_ALLOWMULTISELECT 0)))
  ;; hr: what the call that leaves an object in out answered; use gets the object, which is then released.
  ;; A failed call's hr is the value
  (define (with-object hr use)
    (cond [(negative? hr) hr]
          [else (define object (ptr-ref out _pointer))
                (begin0 (use object) (com-release! object))]))
  (define (path-of item)
    (define hr (item-display-name item SIGDN_FILESYSPATH out))
    (if (negative? hr) hr (ptr-ref out _pointer)))
  (define (paths-of items)
    (define hr (items-count items out))
    (if (negative? hr)
        hr
        (for/list ([i (in-range (ptr-ref out _uint32))]) (with-object (items-at items i out) path-of))))
  (make-dialog
   ;; result: an HRESULT, or for each folder its path (the shell's memory) or the HRESULT that kept it back
   (lambda ()
     (with-object
      (CoCreateInstance CLSID_FileOpenDialog #f CLSCTX_INPROC_SERVER IID_IFileOpenDialog out)
      (lambda (d)
        (ptr-set! out _uint32 0)
        (dialog-options d out)
        (dialog-set-options! d (bitwise-ior options (ptr-ref out _uint32)))
        (when title* (dialog-set-title! d title*))
        ;; a folder that is not there: the dialog opens where it last did
        (when dir*
          (with-object (SHCreateItemFromParsingName dir* #f IID_IShellItem out) (lambda (item) (dialog-set-folder! d item))))
        (define hr (dialog-show d hwnd))
        (if (negative? hr) hr (with-object (dialog-results d out) paths-of)))))
   (lambda (result)
     (define (failed hr) (log-warning "rally win32: folder dialog failed: ~a" (hresult-text hr)))
     (cond
       [(eqv? result cancelled-hresult) #f]
       [(number? result) (failed result) #f]
       [else
        (define paths
          (for/fold ([acc '()] #:result (reverse acc)) ([p (in-list result)])
            (cond [(number? p) (failed p) acc]
                  [else (begin0 (cons (wide-z->string p) acc) (CoTaskMemFree p))])))
        (and (pair? paths) paths)]))
   (filter values (list out title* dir*))))

;; ---- alerts -----------------------------------------------------------------------------------------
(define _TaskDialogIndirect
  (c-type "decltype(TaskDialogIndirect)" (_wfun #:blocking? #t _TASKDIALOGCONFIG-pointer _pointer _pointer _pointer -> _HRESULT)))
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

(define (alert-dialog hwnd message detail buttons default title)
  (define td (task-dialog))
  (if td (labelled-alert td hwnd message detail buttons default title) (message-box hwnd message detail buttons title)))

(define first-id 100)
;; comctl32 sets itself up when the process's first task dialog opens, and that is not safe on two threads at once: one of the
;; two calls then fails with 0x800403E9. Once one has been up, any number may open together (#395). So the first alert opens
;; alone, and those made meanwhile wait on their OS threads until its window shows, or it has returned.
(define first-made? #f)      ; changed on Racket's OS thread; the others by the alerts' own
(define first-thread #f)     ; Windows' number for the first alert's OS thread, once it runs
(define set-up? #f)
(define dialog-class (and (eq? (system-type) 'windows) (wide-string "#32770")))
;; The dialog's window that a thread shows, or #f. Foreign calls only: an alert's OS thread asks too
(define (shown-dialog thread)
  (define (shows? window) (and (eqv? (GetWindowThreadProcessId window #f) thread) (not (zero? (IsWindowVisible window)))))
  (let next ([after #f])
    (define window (FindWindowExW #f after dialog-class #f))
    (and window (if (shows? window) window (next window)))))
(define (wait-for-first-alert)
  (let wait ()
    (cond [set-up? (void)]
          [(and first-thread (shown-dialog first-thread)) (set! set-up? #t)]
          [else (Sleep 10) (wait)])))

(define (labelled-alert td hwnd message detail buttons default title)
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
  (define pressed (malloc _int 'raw))
  (ptr-set! pressed _int 0)
  (define first? (not first-made?))
  (set! first-made? #t)
  (make-dialog
   (lambda ()
     (if first? (set! first-thread (GetCurrentThreadId)) (wait-for-first-alert))
     (define cookie (ActivateActCtx (car td)))   ; a thread's own
     (define hr ((cdr td) cfg pressed #f #f))
     (when cookie (DeactivateActCtx 0 cookie))
     (when first? (set! set-up? #t))
     hr)
   (lambda (hr)
     (define button (ptr-ref pressed _int))
     (cond
       [(negative? hr) (log-warning "rally win32: TaskDialogIndirect failed: ~a" (hresult-text hr)) #f]
       [(<= first-id button (+ first-id (length buttons) -1)) (- button first-id)]
       [else #f]))   ; IDCANCEL: Escape or the close box
   (list* pressed bs strings)
   #:over hwnd))

;; MessageBoxW: OK, OK/Cancel or Yes/No/Cancel, by how many buttons; the labels are Windows'
(define (message-box hwnd message detail buttons title)
  (define n (length buttons))
  (define type (case n [(1) 0] [(2) 1] [else 3]))   ; MB_OK, MB_OKCANCEL, MB_YESNOCANCEL
  (define words (wide-string (if detail (string-append message "\n\n" detail) message)))
  (define caption (wide-string (or title "")))
  (make-dialog
   (lambda () (MessageBoxW hwnd words caption type))
   (lambda (r)
     ;; IDOK 1, IDCANCEL 2, IDYES 6, IDNO 7
     (case n
       [(1) (and (= r 1) 0)]
       [(2) (case r [(1) 0] [(2) 1] [else #f])]
       [else (case r [(6) 0] [(7) 1] [else #f])]))
   (list words caption)
   #:over hwnd))
