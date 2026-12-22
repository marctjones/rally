#lang racket/base
;; A window for the host services on Windows (layer 3; rally #361): what the system sends about a global shortcut or the icon in the
;; notification area comes to a window, though the program may have none open. The backend's pump dispatches its messages with the
;; others. It is never shown, but it is no message-only window: those cannot own a menu, nor hear that the taskbar was made anew.
;;
;;   (service-hwnd)                 the window, made when it is first asked for
;;   (on-service-message! m proc)   (proc wParam lParam) for each message m, in atomic mode: it queues and must not block
;;   (registered-message name)      the number of a message that Windows sends by name
(require ffi/unsafe "ffi.rkt" "../native/callback.rkt")
(provide service-hwnd on-service-message! registered-message)

(define WS_EX_TOOLWINDOW #x80)           ; on no taskbar and not among the windows Alt+Tab shows
(define-user32 RegisterWindowMessageW (_wfun _LPCWSTR -> _UINT))
(define registered-message RegisterWindowMessageW)

(define handlers (make-hasheqv))
(define (on-service-message! m proc) (hash-set! handlers m proc))

(define the-wndproc
  (foreign-callback (lambda (hwnd m wp lp)
                      (define proc (hash-ref handlers m #f))
                      (cond [proc (proc wp lp) 0]
                            [else (DefWindowProcW hwnd m wp lp)]))
                    wndproc-type))
(define class-name #f)   ; kept for the process
(define hwnd #f)
(define (service-hwnd)
  (unless hwnd
    (define instance (GetModuleHandleW #f))
    (set! class-name (wide-string "RallyServiceWindow"))
    (define wc (make-WNDCLASSEXW (ctype-sizeof _WNDCLASSEXW) 0 the-wndproc 0 0 instance #f #f #f #f class-name #f))
    (when (zero? (RegisterClassExW wc)) (error 'service-hwnd "RegisterClassExW failed: ~a" (GetLastError)))
    (set! hwnd (CreateWindowExW WS_EX_TOOLWINDOW class-name (wide-string "" 'atomic-interior) WS_POPUP 0 0 0 0 0 #f instance #f))
    (unless hwnd (error 'service-hwnd "CreateWindowExW failed: ~a" (GetLastError))))
  hwnd)
