#lang racket/base
;; The Cocoa backend (layer 3, macOS only): host/native/backend.rkt's interface on AppKit, with no
;; racket/gui. Each window is an NSWindow whose content view, RallyView, is Rally's own. The view
;; shows the driver's frame (present.rkt), turns AppKit's mouse, wheel and key events into
;; host events, is the input method's client (NSTextInputClient) for inline composition, and answers
;; VoiceOver (accessibility.rkt). Owning the view is the point: racket/gui's canvas needs its class
;; swapped at run time for the input method, and offers no seam for accessibility.
;;
;;   cocoa-backend          the backend value; host/native/driver.rkt drives it
;;   (window-ns-view h) (window-ns-window h) (window-composition h) (window-presented-argb h x y)
;;   (window-present-path h) (window-accessibility h) (window-cursor h) (start-session! h event data actions picture)
;;   (session?)   for tests
;;   (window-popups h)      its open popups, newest first; (popup-ns-panel p) (popup-ns-view p) (popup-margins p) (popup-presented-argb p x y)
;;
;; Instantiating this module opens AppKit, so only windows/window.rkt loads it, on macOS.
;; It builds the backend. The rest is in modules of their own, the lowest first:
;;   window-state.rkt  a window and a popup, as structs      pointer.rkt     the mouse, the wheel, gestures, cursors
;;   drops.rkt         drags over a window and out           text-input.rkt  keys, the input method, passwords
;;   displays.rkt      the displays, a window's place        view.rkt        RallyView, which hears all of it
;;   popups.rkt        menus and what else is above          window.rkt      a window opened and closed
;;   look.rkt          the Mac's colours, font and motion    dialogs.rkt     alerts and file panels
(require "ffi.rkt" "app.rkt" "present.rkt" "../native/backend.rkt" "pasteboard.rkt" "print.rkt" "backdrop.rkt"
         (only-in "global-keys.rkt" cocoa-global-keys) (only-in "notifications.rkt" cocoa-notifications) (only-in "tray.rkt" cocoa-tray)
         (only-in "app-progress.rkt" cocoa-app-progress) (only-in "keep-awake.rkt" cocoa-keeper) "window-state.rkt" "pointer.rkt" "drops.rkt" "text-input.rkt" "displays.rkt"
         "popups.rkt" "window.rkt" "look.rkt" "dialogs.rkt")
(provide cocoa-backend use-private-pasteboard! window-ns-view window-ns-window window-composition window-presented-argb
         window-present-path window-accessibility window-closed? window-cursor window-popups popup-ns-panel popup-ns-view popup-margins
         popup-presented-argb window-refresh
         start-session! session?)

(import-class NSURL NSAppearance)

(define cocoa-backend
  (make-backend
   #:name 'cocoa #:frame-kinds presentable-kinds #:start! (lambda () (start!) (observe-appearance!))
   #:event-evt event-evt #:pump! pump!
   #:open-window open-window #:window-present! present! #:window-size size-of #:window-scale scale-of
   #:window-set-title! (lambda (w s) (with-autorelease (tellv (window-ns-window w) setTitle: #:type _NSString s)))
   #:window-close! window-close! #:window-request-frame! request-frame!
   #:window-set-input-rect! (lambda (w r) (set-window-caret! w r))
   #:window-set-input-enabled! set-input-enabled!
   #:window-set-menu-bar! set-menu-bar-for! #:window-attach-accessibility! attach-accessibility!
   #:appearance appearance #:choose-file! choose-file! #:ask-choice! ask-choice!
   #:screens screens #:window-set-fullscreen! set-fullscreen! #:window-set-cursor! set-cursor!
   #:window-placement window-place #:window-to-front! to-front! #:window-begin-drag! begin-drag!
   #:window-answer-drag! set-window-answer!
   #:popups cocoa-popups
   ;; the dot in the close box, and the file's icon beside the title
   #:window-set-edited! (lambda (w on?) (with-autorelease (tellv (window-ns-window w) setDocumentEdited: #:type _BOOL on?)))
   #:window-set-file! (lambda (w path)
                        (with-autorelease
                          (tellv (window-ns-window w) setRepresentedURL: (and path (tell NSURL fileURLWithPath: #:type _NSString path)))))
   #:window-set-dark! (lambda (w dark?)
                        (with-autorelease
                          (tellv (window-ns-window w) setAppearance:
                                 (tell NSAppearance appearanceNamed: #:type _NSString (if dark? "NSAppearanceNameDarkAqua" "NSAppearanceNameAqua")))))
   #:window-resize! resize! #:window-set-secure-input! set-secure-input!
   #:services (list cocoa-clipboard cocoa-global-keys cocoa-notifications cocoa-tray cocoa-app-progress cocoa-keeper
                    (make-cocoa-backdrops place-of-backdrop)
                    (cocoa-print-service queue-event! (lambda (w) (and (not (window-closed? w)) (window-ns-window w)))))
   #:capabilities (make-host-capabilities #:os 'macos)))
