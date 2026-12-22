#lang racket/base
;; Progress on the taskbar buttons on Windows (layer 3; rally #361): ITaskbarList3, for every window that is open when it is said.
;;
;;   (win32-app-progress windows) -> the service the backend lists (host/app-progress.rkt); (windows) -> their HWNDs
;;
;; The calls are not #:blocking?, as com.rkt's are: the taskbar is another process, and while it is asked Windows may call a window
;; procedure of ours.
(require ffi/unsafe "ffi.rkt" (only-in "com.rkt" guid) "../app-progress.rkt")
(provide win32-app-progress)

(define-ole32 CoCreateInstance/plain (_wfun _pointer _pointer _DWORD _pointer (object : (_ptr o _pointer atomic-interior)) -> (result : _HRESULT)
                                            -> (and (not (negative? result)) object))
  #:c-id CoCreateInstance)
(define CLSID_TaskbarList (guid "56FDF344-FD6D-11D0-958A-006097C9A090"))
(define IID_ITaskbarList3 (guid "EA1AFB91-9E28-4B86-90E9-9F8A5EEFAF1D"))
(define CLSCTX_INPROC_SERVER 1)
(define COINIT_APARTMENTTHREADED 2)
(define ((method index . types) object . arguments)
  (apply (ptr-ref (ptr-ref object _pointer) (_cprocedure (cons _pointer types) _HRESULT) index) object arguments))
(define init! (method 3))
(define set-value! (method 9 _HWND _uint64 _uint64))
(define set-state! (method 10 _HWND _int))
(define TBPF_NOPROGRESS 0) (define TBPF_INDETERMINATE 1) (define TBPF_NORMAL 2)

(define taskbar 'unasked)
(define (the-taskbar)
  (when (eq? taskbar 'unasked)
    (CoInitializeEx #f COINIT_APARTMENTTHREADED)          ; for the process's life; says no, harmlessly, when it has been already
    (define object (CoCreateInstance/plain CLSID_TaskbarList #f CLSCTX_INPROC_SERVER IID_ITaskbarList3))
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
