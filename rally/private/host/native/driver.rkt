#lang racket/base
;; The native host driver (layer 3; design §5): everything a window needs that is the same on every
;; OS, over a backend (backend.rkt) that has only the OS calls. Per window it owns the root, the
;; frame it is drawn on, at the window's scale, frame pacing and the accessibility session; for the process
;; it runs one loop that drains the backend's events and the roots' deadlines.
;;
;;   (open-native-window b tree #:title s #:width w #:height h #:theme t) -> native-window
;;       t: a theme or a thunk giving one, as make-root takes; with #:follow-appearance a procedure
;;       (system-look.rkt's look -> theme), the window follows what the desktop says of looks. #:can-close?
;;       is asked first when the person closes the window: a thunk, and on #f, or a raise, it stays; or a procedure of
;;       one argument, and it stays until that argument, a thunk, is called. #:on-close
;;       is a thunk run (on the host's thread) when the person closes the window, before it closes;
;;       native-window-close! does not run it. #:on-activate gets #t when the window becomes the one
;;       the keyboard goes to (the key window) and #f when it stops being it, on the host's thread.
;;       #:x #:y #:screen: its corner in that display; #:placement: where a window was (placement.rkt), which wins
;;       over them and the size; #:title, #:edited? (whether there are unsaved changes) and #:file (the path it shows,
;;       or #f): values, or signals that it follows while it is open; #:min-width #:min-height, of the content; #:resizable?; #:icon.
;;       #:owner: a window this one stays in front of and closes with (its on-close runs then; can-close? is not
;;       asked). #:modal?: until it closes, its owner takes no input, and a click there brings this one forward.
;;       That is a rule for the owner's events (blocker in driver/window.rkt): the loop goes on as always
;;       #:clock: what its transitions run by, as make-root takes it. #:by-hand?: a test turns it (host/headless.rkt): the loop does
;;       not tell its root the time (root-tick!), and its callbacks run in the parameters of whoever turns it, not in its opener's
;;   (native-window-placement w)      where w is; (native-window-to-front! w)
;;   (native-window-root w)  (native-window-close! w)  (native-window-render! w)
;;   (native-window-request-close! w)   closes it as the person does: asks can-close?, and runs on-close
;;   (native-window-set-title! w s)   the title bar's text
;;   (native-window-resize! w width height)   its content's size; #f for one is what the tree takes by itself (root.rkt's
;;       root-natural-size). One that is maximized or fills the display gets it when it goes back
;;   The loop. One thread turns it, the interface thread (base/interface-thread.rkt). By default that is whoever calls the
;;   next two; after native-host-own-loop! it is a thread of the driver's
;;   (native-host-run! b)    returns when b's last window has closed: runs the loop on this thread till then, or, where the
;;       loop has a thread of its own, waits
;;   (native-host-step! b #:timeout s)  one turn of it;  (open-windows b)
;;   (native-host-own-loop! b)   from now on b's loop runs on a thread of its own, which native-host-call starts when it is
;;       first needed. What a callback raises there is reported, and the loop goes on
;;   (native-host-call b thunk) -> what thunk returns   thunk runs on the interface thread: at once if this is that thread, or
;;       can be; else at the loop's next turn, with this thread's parameters, while this thread waits. What it raises is raised here
;;   (native-host-queue! b thunk)   run thunk on the host's thread at the loop's next turn, or a later one when
;;                                  what was queued before it takes that turn's share
;;   (native-host-after! b ms thunk) -> cancel   run thunk once, ms from now (cancel: a thunk)
;;   (native-clipboard b)               the system's clipboard (clipboard.rkt), whose later answers come on the host's thread
;;   (native-set-clipboard-text! b s)   sets the system clipboard, plain text
;;   (native-request-clipboard-text b on-text)   (on-text text-or-#f), once it has come
;;   (native-window-choose-file! w mode on-done #:title #:directory #:name #:filters #:multiple? #:add-ending?)
;;       an open ('open) or save ('save) dialog over w; #:add-ending? #f keeps the system from adding an ending to a name; on-done gets a list of path strings, or #f
;;       when cancelled, on the host's thread. For w a backend, the dialog stands alone, over no window
;;   (native-window-ask-choice! w message buttons on-done #:title #:detail #:default)
;;       the OS's alert over w (1 to 3 buttons); on-done gets the chosen button's index, or #f when
;;       dismissed, on the host's thread. For w a backend, it stands alone, as a dialog does
;;   (native-host-wait b start) -> v   start: (done -> any); runs b's loop until (done v) is
;;       called, then returns v. The modal pattern (an alert's answer, before Quit goes on); it may
;;       be called from a handler the loop is running, and nests. On another thread it waits, and start runs in the loop
;;   (native-window-hear! w event)   what the loop does with an event of the backend's for w; -> for a key, whether something took it
;;   (native-window-request-frame! w)   a frame at the loop's next turn, if none is asked for yet
;;   (native-window-frame w)  (native-window-frames w)  (native-window-damage w)   what it is drawn on, or #f before its first
;;       frame; how many frames it has had; what the last one drew
;;   (native-window-frame-times w)  milliseconds of the last frames (style, layout, paint, present),
;;                                  newest first, for the frame-time comparison
;;
;; Frames: a root asks for a frame (its #:request-frame), the driver asks the backend once
;; (window-request-frame!), and the backend's frame clock answers with a host-frame event, so a
;; burst of input costs one frame per vsync.
;;
;; This module is what the hosts' facade and the tests require, with the contracts. The work is in driver/, the lowest first:
;;   work.rkt      queued thunks and timers, and whose settings a callback runs in
;;   window.rkt    the struct, the windows that are open, the start of a backend     frames.rkt     a frame painted and presented
;;   drags.rkt     drags that the system has                                         opening.rkt    a window opened and closed
;;   dialogs.rkt   file choosers and alerts                                          dispatch.rkt   what each event does
;;   loop.rkt      the loop's turns, and calls from other threads
(require racket/contract/base "../../tree/element.rkt" "../../tree/signal.rkt" "../../tree/clipboard.rkt" "../../drawing/system-look.rkt" "../../drawing/theme.rkt"
         (only-in "../../drawing/picture.rkt" picture?) (only-in "../../runtime/root.rkt" root?)
         (only-in "../../tree/service.rkt" host-service?) "backend.rkt" "placement.rkt"
         (only-in "../../drawing/drawing-backend.rkt" frame?) (only-in "../../base/geom.rkt" rect?)
         (only-in "driver/work.rkt" current-event-wrapper native-host-after! native-host-queue!)
         (only-in "driver/window.rkt" native-window-backend native-window-frame native-window-frames native-window-damage request! extent/c native-clipboard native-host-callback native-host-services native-request-clipboard-text
                  native-screens native-set-clipboard-text! native-system-look native-window-active? native-window-closed? native-window-handle
                  native-window-placement native-window-root native-window-size native-window-title native-window-to-front! native-window?
                  open-windows)
         (only-in "driver/frames.rkt" native-window-frame-times native-window-render!)
         (only-in "driver/opening.rkt" can-close/c native-window-close! native-window-request-close! native-window-resize!
                  native-window-set-title! open-native-window)
         (only-in "driver/dialogs.rkt" native-window-ask-choice! native-window-choose-file!)
         (only-in "driver/loop.rkt" native-window-hear! native-host-call native-host-own-loop! native-host-run! native-host-step! native-host-wait))
(provide
 (contract-out
  [open-native-window (->* (backend? element?)
                           (#:title (or/c string? signal?) #:edited? (or/c boolean? signal?)
                            #:file (or/c #f path-string? signal?) #:width (or/c real? 'content) #:height (or/c real? 'content) #:theme (or/c #f theme/c)
                            #:follow-appearance (or/c #f (-> system-look? (or/c #f theme/c)))
                            #:can-close? can-close/c #:on-close (-> any) #:on-activate (-> boolean? any)
                            #:x (or/c #f rational?) #:y (or/c #f rational?) #:screen (or/c #f exact-nonnegative-integer?)
                            #:placement (or/c #f placement?) #:min-width (or/c (>=/c 0) 'content) #:min-height (or/c (>=/c 0) 'content)
                            #:resizable? boolean? #:owner (or/c #f native-window?) #:modal? boolean? #:icon (or/c #f picture?)
                            #:clock (or/c #f (-> real?)) #:by-hand? boolean?)
                           native-window?)]
  [native-window-placement (-> native-window? placement?)]
  [native-window-size (-> native-window? (values exact-positive-integer? exact-positive-integer?))]
  [native-window-active? (-> native-window? boolean?)]
  [native-window-to-front! (-> native-window? void?)]
  [native-window? (-> any/c boolean?)]
  [native-window-closed? (-> native-window? boolean?)]
  [current-event-wrapper (parameter/c (-> (-> any) any))]
  [native-window-root (-> native-window? root?)]
  [native-window-title (-> native-window? string?)]
  [native-window-handle (-> native-window? any/c)]
  [can-close/c contract?]
  [native-window-close! (-> native-window? void?)]
  [native-window-request-close! (-> native-window? void?)]
  [native-window-resize! (-> native-window? (or/c #f extent/c) (or/c #f extent/c) void?)]
  [native-window-set-title! (-> native-window? string? void?)]
  [native-window-render! (-> native-window? void?)]
  [native-window-backend (-> native-window? backend?)]
  [native-window-hear! (-> native-window? host-event? any)]
  [rename request! native-window-request-frame! (-> native-window? any)]
  [native-window-frame (-> native-window? (or/c #f frame?))]
  [native-window-frames (-> native-window? exact-nonnegative-integer?)]
  [native-window-damage (-> native-window? (listof rect?))]
  [native-window-frame-times (-> native-window? (listof real?))]
  [native-host-run! (->* (backend?) (#:until (-> boolean?)) void?)]
  [native-host-step! (->* (backend?) (#:timeout (or/c #f (>=/c 0)) #:also evt?) void?)]
  [open-windows (-> backend? (listof native-window?))]
  [native-host-own-loop! (-> backend? void?)]
  [native-host-call (-> backend? (-> any) any)]
  [native-host-queue! (-> backend? (-> any) void?)]
  [native-host-after! (-> backend? (>=/c 0) (-> any) (-> void?))]
  [native-screens (-> backend? (listof host-screen?))]
  [native-host-services (-> backend? boolean? (listof host-service?))]
  [native-host-callback (-> procedure? procedure?)]
  [native-system-look (-> backend? system-look?)]
  [native-clipboard (-> backend? clipboard?)]
  [native-set-clipboard-text! (-> backend? string? void?)]
  [native-request-clipboard-text (-> backend? (-> (or/c #f string?) any) void?)]
  [native-window-ask-choice! (->* ((or/c native-window? backend?) string? (listof string?) (-> (or/c #f exact-nonnegative-integer?) any))
                                  (#:title (or/c #f string?) #:detail (or/c #f string?)
                                   #:default (or/c #f exact-nonnegative-integer?))
                                  (-> any))]
  [native-host-wait (-> backend? (-> (-> any/c void?) any) any/c)]
  [native-window-choose-file! (->* ((or/c native-window? backend?) (or/c 'open 'save 'folder)
                                    (-> (or/c #f (listof string?)) any))
                                   (#:title (or/c #f string?) #:directory (or/c #f path-string?)
                                    #:name (or/c #f string?) #:filters (listof (list/c string? (listof string?)))
                                    #:multiple? boolean? #:add-ending? boolean?)
                                   void?)]))
