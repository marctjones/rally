#lang racket/base
;; Rally's windows, on the host chosen at startup (layer 8): the same operations whichever host runs
;; them. RALLY_HOST names it:
;;   gui     racket/gui (host/gui/window.rkt), on every platform: the default and the fallback
;;   cocoa   macOS: AppKit directly, through the native driver (host/native/driver.rkt) and the Cocoa
;;           backend (host/cocoa/), with no racket/gui
;;   gtk     Linux (GNOME and others, Wayland or X11): GTK 4 through the native driver and the GTK
;;           backend (host/gtk/). GTK 4 cannot share a process with racket/gui's GTK 3, so this
;;           host and the gui host never mix; its menu bar is drawn by Rally (rally #37), so
;;           set-menu-bar! does nothing there yet
;; The native hosts are spikes until their go/no-go (rally #52, #53), so unset means gui. Only the
;; chosen host's modules are instantiated: with cocoa, racket/gui is never loaded.
;;
;; A native host's windows are driven while wait-for-windows (or run-host-step!) runs on the thread
;; that opened them; racket/gui's run on its own eventspace.
;;
;;   (current-host) -> 'cocoa, 'gtk or 'gui
;;   (open-window tree #:title #:width #:height #:theme) -> a window
;;   (window-root w)  (window-close! w)  (window-closed? w)  (window-run-frame! w)
;;   (set-menu-bar! mb)      menu-bar.rkt's data as the menu bar, updated in place
;;   (wait-for-windows)      returns when every window is closed
;;   (run-host-step! #:timeout s)   one turn of a native host's loop (tests, benchmarks)
(require racket/runtime-path racket/contract/base "../menu-bar.rkt" (only-in "../element.rkt" element?)
         (only-in "../root.rkt" root?) "native/driver.rkt" (only-in "native/backend.rkt" backend-window-set-menu-bar!))
(define size/c (and/c real? positive?))
(provide
 (contract-out
  [current-host (-> (or/c 'cocoa 'gtk 'gui))]
  [open-window (->* (element?) (#:title string? #:width size/c #:height size/c #:theme any/c) any/c)]
  [window-root (-> any/c root?)]
  [window-close! (-> any/c any)]
  [window-closed? (-> any/c boolean?)]
  [window-run-frame! (-> any/c any)]
  [set-menu-bar! (-> menu-bar*? any)]
  [wait-for-windows (-> any)]
  [run-host-step! (->* () (#:timeout (or/c #f (>=/c 0))) any)]))

(define-runtime-module-path-index gui-host "gui/window.rkt")
(define-runtime-module-path-index cocoa-backend-module "cocoa/backend.rkt")
(define-runtime-module-path-index gtk-backend-module "gtk/backend.rkt")

(define (choose)
  (define h (getenv "RALLY_HOST"))
  (cond
    [(equal? h "cocoa")
     (if (eq? (system-type 'os) 'macosx) 'cocoa
         (begin (log-warning "rally: RALLY_HOST=cocoa needs macOS; using racket/gui") 'gui))]
    [(equal? h "gtk")
     (if (eq? (system-type 'os) 'unix) 'gtk
         (begin (log-warning "rally: RALLY_HOST=gtk needs Linux or another Unix; using racket/gui") 'gui))]
    [(member h '(#f "" "gui")) 'gui]
    [else (log-warning "rally: unknown RALLY_HOST ~s; using racket/gui" h) 'gui]))
(define host (choose))
(define (current-host) host)

(define (gui name) (dynamic-require gui-host name))
(define the-backend #f)
(define (backend)
  (unless the-backend
    (set! the-backend (if (eq? host 'gtk)
                          (dynamic-require gtk-backend-module 'gtk-backend)
                          (dynamic-require cocoa-backend-module 'cocoa-backend))))
  the-backend)
(define (native?) (memq host '(cocoa gtk)))

(define current-bar #f)

(define (open-window tree #:title [title ""] #:width [width 480] #:height [height 320] #:theme [theme #f])
  (cond
    [(native?)
     (define w (open-native-window (backend) tree #:title title #:width width #:height height #:theme theme))
     (when current-bar (set-bar! w current-bar))
     w]
    [else ((gui 'open-window) tree #:title title #:width width #:height height #:theme theme)]))

(define (window-root w) (if (native?) (native-window-root w) ((gui 'window-root) w)))
(define (window-close! w) (if (native?) (native-window-close! w) ((gui 'window-close!) w)))
(define (window-closed? w)
  (if (native?) (not (memq w (open-windows (backend)))) ((gui 'window-closed?) w)))
(define (window-run-frame! w) (if (native?) (native-window-render! w) ((gui 'window-run-frame!) w)))

(define (set-bar! w mb) ((backend-window-set-menu-bar! (backend)) (native-window-handle w) mb))
(define (set-menu-bar! mb)
  (cond
    [(native?) (set! current-bar mb)
               (for ([w (in-list (open-windows (backend)))]) (set-bar! w mb))]
    [else ((gui 'set-menu-bar!) mb)]))

(define (wait-for-windows) (if (native?) (native-host-run! (backend)) ((gui 'wait-for-windows))))
(define (run-host-step! #:timeout [timeout 0])
  (if (native?) (native-host-step! (backend) #:timeout timeout) (void)))
