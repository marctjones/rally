#lang racket/base
;; The GTK 4 backend (layer 3; host/native/backend.rkt): GNOME and other Linux desktops, on Wayland
;; or X11. GTK provides the window and its input only: each window is a GtkWindow holding one
;; GtkDrawingArea, and the area's draw function paints the frame the driver presented, which this
;; backend keeps in a Cairo image surface of its own at the window's device pixels.
;;
;;   gtk-backend          the backend value (GTK starts on the first window)
;;   (gtk-window-widget h)  (gtk-window-popup-widgets h)   its GtkWindow, and the GtkPopovers open on it, for tests
;;   (gtk-window-input-method h)   its GtkIMContext, for tests
;;   (gtk-window-popup-frames h)   the device pixels, across and down, and the scale of what each of those shows, for tests
;;   (gtk-available?)     #t, or a string saying why not (no display, GTK 4 missing, GTK 3 loaded)
;;
;; Scale: GTK 4.12 and later report the surface's scale as a real (1.25 on Wayland with fractional
;; scaling); the frame is drawn at that scale, so a 125% desktop gets 125% pixels.
;; The event loop: GLib's default main context, iterated in atomic mode when its file descriptors
;; or timeouts are ready (racket/gui's GTK pump does the same); signal handlers only translate and
;; queue host events. GTK's own accessibility tree is turned off (GTK_A11Y=none): Rally's goes to
;; AT-SPI through AccessKit instead (host/gtk/accesskit.rkt).
;; Menus: a Linux window has no native menu bar here; Rally draws its own (rally #37,
;; elements/menu-strip.rkt, put in place by windows/window.rkt), so window-set-menu-bar! does nothing.
;; Alt alone comes as the key 'alt, for the bar's Alt.
;; Drag and drop (rally #16; drag.rkt has GDK's side): every step is a signal, so nothing here waits. The driver's answer
;; to a move over the window reaches GDK when it comes, and a drop is finished with what the driver then did.
;;
;; This module starts GTK and builds the backend. The rest is in modules of their own, the lowest first:
;;   loop.rkt         the loop, the queue, signals      look.rkt          the desktop's colours, font and motion
;;   gwin.rkt         a window's widgets and picture    displays.rkt      the displays, a window's place on them
;;   text-input.rkt   keys and the input method         clipboard.rkt     the clipboard, and answers from other programs
;;   drops.rkt        drags over a window and out       popups.rkt        menus and what else is above a window
;;   dialogs.rkt      file dialogs and alerts           accessibility.rkt AT-SPI
;;   window.rkt       a window opened and closed        pointer.rkt       the mouse, pens, fingers, the touchpad
(require (rename-in racket/contract/base [-> c:->]) ffi/unsafe ffi/unsafe/atomic
         "../native/backend.rkt" "../native/event-queue.rkt" "../../drawing/system-look.rkt" "ffi.rkt" "gl.rkt" (only-in "../../drawing/card.rkt" card-wanted)
         "loop.rkt" "look.rkt" "gwin.rkt" "displays.rkt" "text-input.rkt" "clipboard.rkt" "drops.rkt" "popups.rkt" "dialogs.rkt" "accessibility.rkt" "window.rkt"
         "print.rkt" (only-in "global-keys.rkt" gtk-global-keys) (only-in "notifications.rkt" gtk-notifications) (only-in "tray.rkt" gtk-tray)
         (only-in "app-progress.rkt" gtk-app-progress) (only-in "keep-awake.rkt" gtk-keeper))
(provide gtk-backend gtk-set-app-name! gtk-set-activation-token!      ; loaded late, so plain names (base/late.rkt)
         (contract-out [gtk-available? (c:-> (or/c #t string?))]
                       [gtk-window-widget (c:-> any/c any/c)]
                       [gtk-window-popup-widgets (c:-> any/c (listof any/c))]
                       [gtk-window-input-method (c:-> any/c any/c)]
                       [gtk-window-popup-frames (c:-> any/c (listof (list/c exact-nonnegative-integer? exact-nonnegative-integer? real?)))]
                       [gtk-window-draw-times (c:-> any/c (listof real?))]))

;; ---- starting GTK ---------------------------------------------------------------------------------
(define started? #f)

(define (gtk-available?)
  (cond
    [(not gtk-lib) "libgtk-4 is not installed"]
    [(not (or (getenv "WAYLAND_DISPLAY") (getenv "DISPLAY"))) "no display: neither WAYLAND_DISPLAY nor DISPLAY is set"]
    [(gtk3-loaded?) "GTK 3 is already loaded in this process (by the classic GUI host); GTK 4 cannot share it"]
    [else #t]))
(define (gtk3-loaded?)
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (and (get-ffi-obj "gtk_widget_get_type" #f _fpointer (lambda () #f))
         (get-ffi-obj "gtk_container_add" #f _fpointer (lambda () #f))
         #t)))

;; The name a program gave itself; GTK takes one, before the first window
(define app-name #f)
(define (gtk-set-app-name! s) (set! app-name s))
(define (start!)
  (unless started?
    (define ok (gtk-available?))
    (unless (eq? ok #t) (error 'gtk-backend "cannot start GTK 4: ~a" ok))
    ;; Rally's accessibility tree is the one AT-SPI should see, not GTK's empty drawing area
    (unless (getenv "GTK_A11Y") (putenv "GTK_A11Y" "none"))
    ;; GTK only shows the picture that Rally drew, and Cairo does that as well as OpenGL, whose driver takes 59 MB when it draws in software
    ;; So GTK need not load it at all, 30 MB more. A person who names a renderer, or sets the variable that this uses, has what they ask for
    (define no-gl (if (>= (gtk_get_minor_version) 16) '("GDK_DISABLE" . "gl") '("GDK_DEBUG" . "gl-disable")))
    ;; Where Rally itself draws with OpenGL (gl.rkt), GTK shows its textures with OpenGL too
    (define theirs? (getenv "GSK_RENDERER"))
    (define no-gl? (not (or (card-wanted) theirs? (getenv (car no-gl)))))
    (unless theirs? (putenv "GSK_RENDERER" "cairo"))
    (when no-gl? (putenv (car no-gl) (cdr no-gl)))
    ;; A C program's GTK takes its program name from argv; Racket's passes none, and without one GTK
    ;; writes a truncated entry into the desktop's shared recently-used.xbel after a file dialog
    (unless (g_get_prgname)
      (define-values (_dir run-file _must-be-dir?) (split-path (find-system-path 'run-file)))
      (g_set_prgname (path->string run-file)))
    (define ready? (gtk_init_check))
    ;; read by now, and not for the programs that this one starts
    (when no-gl? (environment-variables-set! (current-environment-variables) (string->bytes/utf-8 (car no-gl)) #f))
    (unless ready? (error 'gtk-backend "gtk_init_check failed"))
    ;; GTK reads this when it makes the first window
    (when (and (card-wanted) (start-gl!) (not theirs?)) (putenv "GSK_RENDERER" "ngl"))
    ;; the name GTK files recent documents under: set-app-name!'s, else RALLY_APP_NAME. Set unasked, since
    ;; g_get_application_name answers with the program name when none is set.
    (g_set_application_name (or app-name (getenv "RALLY_APP_NAME") "Rally"))
    (start-appearance!)
    (strip-popovers!)
    (set! started? #t)))

;; GTK has one theme for all of a program's windows, so the title bars go by the window that said it last.
(define (set-dark! gw dark?)
  (define settings (gtk_settings_get_default))
  (when settings (call-as-atomic (lambda () (set-int-property! settings "gtk-application-prefer-dark-theme" (if dark? 1 0))))))

;; ---- the backend ------------------------------------------------------------------------------------

(define gtk-backend
  (make-backend
   #:name 'gtk #:frame-kinds '(gl) #:start! start!
   #:event-evt (lambda () (apply choice-evt the-glib-evt (event-queue-evt queue) (semaphore-peek-evt answers-sema)
                                  (bridge-events)))
   #:pump! (lambda ()
             (pump-glib!)
             (deliver-answers!)
             (pump-bridges!)
             (without-crossings (event-take! queue)))
   #:open-window (lambda (o) (start!) (open-window o)) #:window-pixels! window-pixels! #:window-present! present! #:window-size window-size #:window-scale scale-of
   #:window-set-title! (lambda (gw s) (call-as-atomic (lambda () (gtk_window_set_title (gwin-window gw) s))))
   #:window-close! close! #:window-request-frame! request-frame!
   #:window-set-input-rect! set-input-rect! #:window-set-input-enabled! set-input-enabled!
   #:window-set-menu-bar! (lambda (gw menus) (void))
   #:window-attach-accessibility! attach-accessibility
   #:appearance current-look
   #:choose-file! choose-file! #:ask-choice! ask-choice!
   #:screens screens #:window-set-fullscreen! set-fullscreen!
   #:window-set-cursor! set-cursor!
   #:window-placement window-place #:window-to-front! to-front! #:window-begin-drag! begin-drag!
   #:window-answer-drag! answer-drag!
   #:popups gtk-popups
   #:window-set-edited! #f #:window-set-file! #f #:window-set-dark! set-dark! #:window-resize! resize! #:window-set-secure-input! set-secure-input!
   #:services (list system-clipboard
                    (gtk-global-keys post!) (gtk-notifications post!) gtk-app-progress gtk-keeper
                    ;; GNOME's panel is dark whatever the scheme
                    (gtk-tray post! (lambda () (or (eq? (system-look-scheme (current-look)) 'dark) (regexp-match? #rx"GNOME" (or (getenv "XDG_CURRENT_DESKTOP") ""))))
                              on-look-change!)
                    (gtk-print-service post! (lambda (gw) (and (not (gwin-closed? gw)) (gwin-window gw)))))
   #:capabilities (make-host-capabilities #:os 'linux #:native-menu-bar? #f)))
