#lang racket/base
;; Starts the program in an application (rally #398; build.rkt puts this beside it). What fails while the program starts would be
;; written where nobody looks, since an application has no terminal, and the person who opened it would see nothing happen.
;;
;;   (start-program name thunk)   runs thunk. What it raises is told in a box, with name, and then raised again. Started from
;;                                a terminal, the terminal alone tells it; and started by a test, on the host without windows
;;                                (RALLY_HOST=headless) or with RALLY_NO_ACTIVATE=1, the error port alone, since nobody is there to
;;                                close a box, and it would stay on the screen of whoever runs the test (#539)
;;
;; It asks the system itself and nothing of Rally, whose own start may be what fails.
;;
;; The application also starts itself to decode pictures apart (rally/pictures, #445). It is then that program and nothing else.
(require racket/contract/base racket/runtime-path (rename-in ffi/unsafe [-> f:->]) "../rally/private/base/own-program.rkt")
(provide (contract-out [start-program (-> string? (-> any) any)]))

;; loaded only by the program that decodes pictures
(define-runtime-module-path-index picture-worker "../rally/private/drawing/picture-worker-program.rkt")

(define (start-program name thunk)
  (cond [(equal? (current-command-line-arguments) (vector picture-worker-argument)) ((dynamic-require picture-worker 'main))]
        [else (startable-again!) (run-program name thunk)]))
(define (run-program name thunk)
  (with-handlers ([(lambda (e) (not (exn:break? e)))
                   (lambda (e)
                     (unless (or (terminal-port? (current-error-port)) (started-by-a-test?)) (tell name e))
                     (raise e))])
    (thunk)))

(define (started-by-a-test?) (or (equal? (getenv "RALLY_HOST") "headless") (equal? (getenv "RALLY_NO_ACTIVATE") "1")))

(define longest 1500)   ; letters of a message: a box has no scroll bar
(define (tell name e)
  (define message (if (exn? e) (exn-message e) (format "~s" e)))
  (define details (if (> (string-length message) longest) (string-append (substring message 0 longest) "…") message))
  ;; a box that cannot be shown must not take the place of what it was to tell
  (with-handlers ([exn:fail? (lambda (problem) (log-error "rally-bundle: no box could be shown: ~a" (exn-message problem)))])
    ((case (system-type 'os) [(windows) tell-on-windows] [(macosx) tell-on-macos] [else tell-on-linux])
     (format "Something went wrong in ~a" name) details)))

(define (tell-on-windows title details)
  (define MB_ICONERROR #x10) (define MB_SETFOREGROUND #x10000)
  (define MessageBoxW (get-ffi-obj "MessageBoxW" (ffi-lib "user32") (_fun _pointer _pointer _pointer _uint32 f:-> _int)))
  (define-values (words caption) (values (wide details) (wide title)))
  (MessageBoxW #f words caption (bitwise-ior MB_ICONERROR MB_SETFOREGROUND))
  (void/reference-sink words caption))
;; Text as Windows takes it, which stays in its place while the box is up and the program's windows are drawn
(define (wide s)
  (define converter (bytes-open-converter "platform-UTF-8" "platform-UTF-16"))
  (define-values (bs _read _status) (bytes-convert converter (string->bytes/utf-8 (string-append s "\0"))))
  (bytes-close-converter converter)
  (define p (malloc (bytes-length bs) 'atomic-interior))
  (memcpy p bs (bytes-length bs))
  p)

;; Shown by the system, so the program need not be an application yet
(define (tell-on-macos title details)
  (define lib (ffi-lib "/System/Library/Frameworks/CoreFoundation.framework/CoreFoundation"))
  (define kCFStringEncodingUTF8 #x08000100) (define kCFUserNotificationStopAlertLevel 0)
  (define CFStringCreateWithCString
    (get-ffi-obj "CFStringCreateWithCString" lib (_fun (_pointer = #f) _string/utf-8 (_uint32 = kCFStringEncodingUTF8) f:-> _pointer)))
  (define CFRelease (get-ffi-obj "CFRelease" lib (_fun _pointer f:-> _void)))
  (define CFUserNotificationDisplayAlert
    (get-ffi-obj "CFUserNotificationDisplayAlert" lib
                 ;; timeout, level; icon, sound and localization; header, message; three buttons, of which none is OK
                 (_fun _double _ulong (_pointer = #f) (_pointer = #f) (_pointer = #f) _pointer _pointer
                       (_pointer = #f) (_pointer = #f) (_pointer = #f) (_ptr o _ulong) f:-> _int32)))
  (define-values (header message) (values (CFStringCreateWithCString title) (CFStringCreateWithCString details)))
  (CFUserNotificationDisplayAlert 0.0 kCFUserNotificationStopAlertLevel header message)
  (CFRelease header)
  (CFRelease message))

;; GTK 4.10, which Rally needs too. Where there is none, or no display, the desktop's journal has the error
(define (tell-on-linux title details)
  (define gtk (ffi-lib "libgtk-4" '("1" #f)))
  (define-syntax-rule (gtk-function name type) (get-ffi-obj name gtk type))
  (when ((gtk-function "gtk_init_check" (_fun f:-> _bool)))
    (define dialog ((gtk-function "gtk_alert_dialog_new" (_fun #:varargs-after 1 _string/utf-8 _string/utf-8 f:-> _pointer)) "%s" title))
    ((gtk-function "gtk_alert_dialog_set_detail" (_fun _pointer _string/utf-8 f:-> _void)) dialog details)
    (define closed? #f)
    (define on-closed (function-ptr (lambda (_dialog _result _data) (set! closed? #t)) (_fun #:atomic? #t _pointer _pointer _pointer f:-> _void)))
    ((gtk-function "gtk_alert_dialog_choose" (_fun _pointer (_pointer = #f) (_pointer = #f) _pointer (_pointer = #f) f:-> _void)) dialog on-closed)
    (define iterate (get-ffi-obj "g_main_context_iteration" (ffi-lib "libglib-2.0" '("0" #f)) (_fun (_pointer = #f) _bool f:-> _bool)))
    (let loop () (unless closed? (iterate #t) (loop)))
    (void/reference-sink on-closed)))
