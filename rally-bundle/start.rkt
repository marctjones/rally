#lang racket/base
;; Starts the program in an application (rally #398; build.rkt puts this beside it). What fails while the program starts would be
;; written where nobody looks, since an application has no terminal, and the person who opened it would see nothing happen.
;;
;;   (start-program name thunk)   runs thunk. What it raises is told in a box, with name, and then raised again. Started from
;;                                a terminal, the terminal alone tells it
;;
;; It asks the system itself and nothing of Rally, whose own start may be what fails.
;;
;; The application also starts itself to decode pictures apart (rally/pictures, #445). It is then that program and nothing else.
(require "../rally/platform/private/system-library.rkt" racket/contract/base racket/runtime-path (rename-in ffi/unsafe [-> f:->]) "../rally/private/base/own-program.rkt" "../rally/private/base/links.rkt")
(provide (contract-out [start-program (-> string? (-> any) any)]))

;; Before anything else is loaded, the process goes to the root, where the desktop starts applications too, and stays there: macOS looks for a library
;; in the process's folder. Racket has a current folder of its own, and gives that to the programs it starts. system-objc.rkt loads first because
;; Racket's own module for Objective-C would go by that one.
(define-runtime-module-path-index system-objc "../rally/platform/private/system-objc.rkt")
(when (eq? (system-type 'os) 'macosx)
  (void ((get-ffi-obj "chdir" #f (_fun _path f:-> _int)) (string->path "/")))
  (dynamic-require system-objc #f))

;; loaded only by the program that decodes pictures
(define-runtime-module-path-index picture-worker "../rally/private/drawing/picture-worker-program.rkt")

;; Racket collects less garbage from here on, while the program's modules are read (rally #681)
(define-runtime-module-path-index startup "../rally/startup.rkt")

(define (start-program name thunk)
  (define arguments (current-command-line-arguments))
  (cond [(equal? arguments (vector picture-worker-argument)) ((dynamic-require picture-worker 'main))]
        [else (startable-again!)
              (dynamic-require startup #f)
              (parameterize ([current-command-line-arguments (without-what-follows-a-link arguments)]) (run-program name thunk))]))
;; Windows gives the program a link that any web page can make up as (vector link-argument link). More than these two came out of the link (rally #641)
(define (without-what-follows-a-link arguments)
  (if (and (> (vector-length arguments) 1) (equal? (vector-ref arguments 0) link-argument)) (vector (vector-ref arguments 1)) arguments))
(define (run-program name thunk)
  (with-handlers ([(lambda (e) (not (exn:break? e)))
                   (lambda (e)
                     (unless (terminal-port? (current-error-port)) (tell name e))
                     (raise e))])
    (thunk)))

(define longest 1500)   ; letters of a message: a box has no scroll bar
(define (tell name e)
  (define message (if (exn? e) (exn-message e) (format "~s" e)))
  (define details (if (> (string-length message) longest) (string-append (substring message 0 longest) "…") message))
  ;; on the windowless host nothing comes on a person's screen, and nothing waits for a box (rally #539)
  (cond
    [(equal? (getenv "RALLY_HOST") "headless")
     (fprintf (current-error-port) "Something went wrong in ~a\n~a\n" name details)]
    [else
     ;; a box that cannot be shown must not take the place of what it was to tell
     (with-handlers ([exn:fail? (lambda (problem) (log-error "rally-bundle: no box could be shown: ~a" (exn-message problem)))])
       ((case (system-type 'os) [(windows) tell-on-windows] [(macosx) tell-on-macos] [else tell-on-linux])
        (format "Something went wrong in ~a" name) details))]))

(define (tell-on-windows title details)
  (define MB_ICONERROR #x10) (define MB_SETFOREGROUND #x10000)
  (define MessageBoxW (get-ffi-obj "MessageBoxW" (system-library "user32") (_fun _pointer _pointer _pointer _uint32 f:-> _int)))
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
  (define gtk (system-library "libgtk-4" '("1" #f)))
  (define-syntax-rule (gtk-function name type) (get-ffi-obj name gtk type))
  (when ((gtk-function "gtk_init_check" (_fun f:-> _bool)))
    (define dialog ((gtk-function "gtk_alert_dialog_new" (_fun #:varargs-after 1 _string/utf-8 _string/utf-8 f:-> _pointer)) "%s" title))
    ((gtk-function "gtk_alert_dialog_set_detail" (_fun _pointer _string/utf-8 f:-> _void)) dialog details)
    (define closed? #f)
    (define on-closed (function-ptr (lambda (_dialog _result _data) (set! closed? #t)) (_fun #:atomic? #t _pointer _pointer _pointer f:-> _void)))
    ((gtk-function "gtk_alert_dialog_choose" (_fun _pointer (_pointer = #f) (_pointer = #f) _pointer (_pointer = #f) f:-> _void)) dialog on-closed)
    (define iterate (get-ffi-obj "g_main_context_iteration" (system-library "libglib-2.0" '("0" #f)) (_fun (_pointer = #f) _bool f:-> _bool)))
    (let loop () (unless closed? (iterate #t) (loop)))
    (void/reference-sink on-closed)))
