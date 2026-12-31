#lang racket/base
;; Progress on the taskbar buttons on Windows (layer 3; rally #361): ITaskbarList3, for every window; one opened later gets it once
;; the taskbar has made its button (backend.rkt; rally #569).
;;
;;   (win32-app-progress windows) -> the service the backend lists (tree/app-progress.rkt); (windows) -> their HWNDs
;;
;; The taskbar is another process, and while it is asked Windows may call a window procedure of ours.
(require ffi/unsafe "ffi.rkt" (only-in "com.rkt" guid) (only-in "com-object.rkt" com-create com-call) "../../tree/app-progress.rkt")
(provide win32-app-progress)

(define CLSID_TaskbarList (guid "56FDF344-FD6D-11D0-958A-006097C9A090"))
(define IID_ITaskbarList3 (guid "EA1AFB91-9E28-4B86-90E9-9F8A5EEFAF1D"))
(define COINIT_APARTMENTTHREADED 2)
(define init! (com-call 3 'ITaskbarList3::HrInit))
(define set-value! (com-call 9 'ITaskbarList3::SetProgressValue _HWND _uint64 _uint64))
(define set-state! (com-call 10 'ITaskbarList3::SetProgressState _HWND _int))
(define TBPF_NOPROGRESS 0) (define TBPF_INDETERMINATE 1) (define TBPF_NORMAL 2)

(define taskbar 'unasked)
(define (the-taskbar)
  (when (eq? taskbar 'unasked)
    (CoInitializeEx #f COINIT_APARTMENTTHREADED)          ; for the process's life; says no, harmlessly, when it has been already
    (define object (com-create CLSID_TaskbarList IID_ITaskbarList3))
    (set! taskbar (and object (not (negative? (init! object))) object)))
  taskbar)

(define (win32-app-progress windows)
  (make-app-progress
   (lambda (value)
     (define t (the-taskbar))
     (when t
       (for ([hwnd (in-list (windows))])
         (set-state! t hwnd (cond [(not value) TBPF_NOPROGRESS] [(eq? value 'busy) TBPF_INDETERMINATE] [else TBPF_NORMAL]))
         (when (real? value) (set-value! t hwnd (* 100 value) 100)))))
   (lambda () (and (the-taskbar) #t))))
