#lang racket/base
;; The native host interface (layer 3; design §5): what one operating system's window system gives
;; Rally, as a value. A backend is a struct of procedures: one per OS (host/gtk/ on Linux, host/cocoa/
;; on macOS, Win32 later), plus the driver (driver.rkt) that does everything else once for all of
;; them: the root, the frame bitmap, frame pacing, input routing, the accessibility session. So a
;; backend never sees an element, and the driver never sees an OS call. No racket/class, no
;; racket/gui: a process that uses a native backend need not load racket/gui at all (GTK 4 cannot
;; share a process with racket/gui's GTK 3).
;;
;; Threads: the OS calls a backend from its own event loop, often in atomic mode. A backend only
;; translates and queues; the driver's thread syncs on (backend-event-evt b), then calls
;; (backend-pump! b), which runs the OS loop's ready work and returns the queued host events, oldest
;; first. A backend that must draw synchronously inside an OS callback (macOS live resize runs a
;; nested loop) calls the render-now procedure open-window was given.
;;
;; Windows. Sizes and positions are in points (logical pixels); a scale may be fractional (1.25).
;;   (open-window title w h render-now) -> handle        render-now: (-> void), see above
;;   (window-present! h bitmap damage)   bitmap: racket/draw bitmap at the window's scale, its
;;                                       pixels w*scale x h*scale; damage: rects in points changed
;;                                       since the last present. The backend copies what it needs
;;                                       before it returns, so the driver may draw again at once.
;;   (window-size h) -> (values w h)     (window-scale h) -> positive real
;;   (window-set-title! h s)  (window-close! h)  (window-request-frame! h)
;;       request-frame: the backend answers with one host-frame event at its next frame-clock tick
;;   (window-set-input-rect! h r)        the caret, in points, so the input method's candidate
;;                                       window sits beside it; r a geom rect or #f
;;   (window-set-input-enabled! h on?)   a text field has the focus: route keys through the input method
;;   (window-set-menu-bar! h menus)      menus: rally/menu-bar data, or #f; replaced in place
;;   (window-attach-accessibility! h full) -> adapter or #f
;;       full: (-> accessibility-update), the whole tree, for a bridge that (re)starts; the answer
;;       is the procedure the driver hands each accessibility-update (accessibility-bridge.rkt) to,
;;       or #f when this OS has no bridge. Actions come back as host-accessibility-action events,
;;       so they run on the driver's thread.
;; Process-wide.
;;   (start!)  (event-evt) -> evt  (pump!) -> (listof host-event)
;;   (clipboard-text) -> string or #f    (set-clipboard-text! s)
;;   (choose-file! h mode title directory name filters multiple? token)
;;       an open or save dialog that does not block: mode 'open or 'save; title, directory, name
;;       strings or #f; filters (listof (list label (listof glob))), e.g. '(("Markdown" ("*.md")));
;;       when it closes the backend posts (host-file-chosen window token paths), paths a list of
;;       path strings, or #f when cancelled
;;   (ask-choice! h message detail buttons default title token)
;;       the OS's alert, attached to window h where the OS can, that does not block: buttons 1 to 3
;;       labels, the first the rightmost (macOS) or the affirmative one; default the index of the
;;       button Return presses, or #f; detail and title strings or #f. When it closes the backend
;;       posts (host-choice-made window token index), index 0-based, or #f when dismissed
;;   (appearance) -> 'light or 'dark     changes come as host-appearance events
;;   (screens) -> (listof host-screen)   the displays, the main one (with the menu bar) first; each
;;                                       one's x y w h in points in the desktop's coordinates and its
;;                                       scale
;;   (window-set-fullscreen! h screen)   screen: an index into (screens): the window fills that
;;                                       display (a slide show, a presenter view); #f: it leaves full
;;                                       screen. The size change comes as a host-resize event
;;
;; Host events (all transparent structs; window is a handle):
;;   (host-pointer window type x y button clicks mods)   type: 'pointer-down 'pointer-up
;;                                                       'pointer-move 'pointer-leave
;;   (host-wheel window x y dx dy mods)                  dx dy in wheel steps
;;   (host-key window type key mods)                     type: 'key-down 'key-up; key as input.rkt
;;   (host-text window type text start length)           type: 'compose (the composition so far, ""
;;                                                       ends it; start/length its selected part,
;;                                                       in chars) or 'commit
;;   (host-resize window w h scale)  (host-frame window)  (host-close window)
;;   (host-focus window in?)  (host-appearance mode)  (host-menu window id)
;;   (host-accessibility-action window id action arg)    an assistive technology asks for an action
;;   (host-file-chosen window token paths)               a file dialog closed (choose-file!)
;;   (host-choice-made window token index)               an alert closed (ask-choice!)
(require racket/contract/base "../../geom.rkt")

(define point/c real?)
(define scale/c (and/c real? positive?))

(struct host-pointer (window type x y button clicks mods) #:transparent)
(struct host-wheel (window x y dx dy mods) #:transparent)
(struct host-key (window type key mods) #:transparent)
(struct host-text (window type text start length) #:transparent)
(struct host-resize (window w h scale) #:transparent)
(struct host-frame (window) #:transparent)
(struct host-close (window) #:transparent)
(struct host-focus (window in?) #:transparent)
(struct host-appearance (mode) #:transparent)
(struct host-menu (window id) #:transparent)
(struct host-accessibility-action (window id action arg) #:transparent)
(struct host-file-chosen (window token paths) #:transparent)
(struct host-choice-made (window token index) #:transparent)
(struct host-screen (x y w h scale) #:transparent)

(define (host-event? v)
  (or (host-pointer? v) (host-wheel? v) (host-key? v) (host-text? v) (host-resize? v) (host-frame? v)
      (host-close? v) (host-focus? v) (host-appearance? v) (host-menu? v) (host-accessibility-action? v)
      (host-file-chosen? v) (host-choice-made? v)))

(struct backend (name start! event-evt pump!
                 open-window window-present! window-size window-scale window-set-title! window-close!
                 window-request-frame! window-set-input-rect! window-set-input-enabled!
                 window-set-menu-bar! window-attach-accessibility!
                 clipboard-text set-clipboard-text! appearance choose-file! ask-choice!
                 ;; appended (positional): full screen and displays
                 screens window-set-fullscreen!))

(provide
 (struct-out host-pointer) (struct-out host-wheel) (struct-out host-key) (struct-out host-text)
 (struct-out host-resize) (struct-out host-frame) (struct-out host-close) (struct-out host-focus)
 (struct-out host-appearance) (struct-out host-menu) (struct-out host-accessibility-action)
 (struct-out host-file-chosen) (struct-out host-choice-made) (struct-out host-screen)
 (contract-out
  [host-event? (-> any/c boolean?)]
  [struct backend
    ([name symbol?]
     [start! (-> any)]
     [event-evt (-> evt?)]
     [pump! (-> (listof host-event?))]
     [open-window (-> string? point/c point/c (-> any) any/c)]
     [window-present! (-> any/c any/c (listof rect?) any)]
     [window-size (-> any/c (values point/c point/c))]
     [window-scale (-> any/c scale/c)]
     [window-set-title! (-> any/c string? any)]
     [window-close! (-> any/c any)]
     [window-request-frame! (-> any/c any)]
     [window-set-input-rect! (-> any/c (or/c #f rect?) any)]
     [window-set-input-enabled! (-> any/c boolean? any)]
     [window-set-menu-bar! (-> any/c any/c any)]
     [window-attach-accessibility! (-> any/c (-> any/c) (or/c #f (-> any/c any)))]
     [clipboard-text (-> (or/c #f string?))]
     [set-clipboard-text! (-> string? any)]
     [appearance (-> (or/c 'light 'dark))]
     [choose-file! (-> any/c (or/c 'open 'save 'folder) (or/c #f string?) (or/c #f string?) (or/c #f string?)
                       (listof (list/c string? (listof string?))) boolean? any/c any)]
     [ask-choice! (-> any/c string? (or/c #f string?) (listof string?) (or/c #f exact-nonnegative-integer?)
                      (or/c #f string?) any/c any)]
     [screens (-> (listof host-screen?))]
     [window-set-fullscreen! (-> any/c (or/c #f exact-nonnegative-integer?) any)])]))
