#lang racket/base
;; The native host interface (layer 3; design §5): what one operating system's window system gives
;; Rally, as a value. A backend is a struct of procedures: one per OS (host/gtk/ on Linux, host/cocoa/
;; on macOS, host/win32/ on Windows), plus the driver (driver.rkt) that does everything else once for all of
;; them: the root, the frame it draws on, frame pacing, input routing, the accessibility session. So a
;; backend never sees an element, and the driver never sees an OS call. It is made with keywords
;; (`make-backend`). What the host can do that the look and the keys ask is `capabilities`: the system
;; (`os`, as base/host-os.rkt names them), the key conventions (`key-os`), and whether it has a native menu bar.
;; No racket/class, no racket/gui: a process that uses a native backend need not load racket/gui at all
;; (GTK 4 cannot share a process with racket/gui's GTK 3).
;;
;; Threads: the OS calls a backend from its own event loop, often in atomic mode. A backend only
;; translates and queues; the driver's thread syncs on (backend-event-evt b), then calls
;; (backend-pump! b), which runs the OS loop's ready work and returns the queued host events, oldest
;; first. No callback runs Rally code. Where the OS runs a loop of its own inside a dispatch (a window's
;; edge dragged, a native menu open), the backend gives the other threads turns from a callback
;; (turns.rkt), which is why a backend dispatches on a Racket thread that does nothing else.
;; Every procedure a backend gives the OS is made with callback.rkt, so no raise reaches the OS.
;;
;; This is the whole of what a host must provide, and the contract on `backend` states it: the driver
;; asks nothing else of one. test-backend.rkt meets it with no OS at all, and rally-tests/host-contract.rkt
;; checks any backend's behaviour against it.
;;
;; Windows. Sizes and positions are in points (logical pixels); a scale may be fractional (1.25).
;;   (open-window title w h) -> handle
;;   (window-present! h frame damage)    the drawing seam: the driver draws, the backend shows.
;;                                       frame (drawing/drawing-backend.rkt): at the window's scale, its
;;                                       pixels w*scale x h*scale; damage: rects in points changed
;;                                       since the last present. The driver may draw again at once: of a frame
;;                                       on other memory than window-pixels! gave, the backend copies what it needs before it returns.
;;                                       -> #f when the frame is a texture that was lost, and nothing was shown: the driver
;;                                       presents all of it again in memory. Of a frame of pixels
;;                                       the answer says nothing
;;   (window-pixels! h wide high) -> (cons pointer stride) or #f     memory for the window's next frame of pixels in memory, that many wide and high, which the backend
;;                                       shows without a copy (#765). It holds anything. It takes the place of what this gave for the window before, on which nobody
;;                                       draws again, and is there until the first pump! after the window is closed. What the window shows stays until the
;;                                       frame is presented. #f, and so the field, where a backend has none: the driver takes memory of its own
;;   (window-size h) -> (values w h)     (window-scale h) -> positive real
;;   (window-set-title! h s)  (window-close! h)  (window-request-frame! h)
;;   (window-resize! h w ht)             gives its content another size, which the driver keeps at least its smallest. Its
;;                                       corner stays, unless the window would leave what is free of its display. Asked of a
;;                                       window whose state is 'normal; the backend answers with a host-resize
;;   (window-set-edited! h on?)          the system's own mark for unsaved changes; the field is #f where there is none, and
;;                                       then the driver puts one in the title
;;   (window-set-dark! h dark?)          whether the window's theme is dark, before its first frame and when that changes: its
;;                                       title bar is to be so too, whatever the desktop's look
;;   (window-set-file! h path)           the file the window shows, a string, or #f for none; the field is #f where a
;;                                       window's frame shows no file
;;       request-frame: the backend answers with one host-frame event at its next frame-clock tick
;;   (window-set-input-rect! h r)        the caret, in points, so the input method's candidate
;;                                       window sits beside it; r a geom rect or #f
;;   (window-set-input-enabled! h on?)   a text field has the focus: route keys through the input method. Turned off, a
;;                                       composition is given up; it goes off and on between two text fields
;;   (window-set-secure-input! h on?)    a password field has the focus: while the window has the keyboard, no other program
;;                                       may see the keys, and no input method learn them, as far as the system can do that. Told only when it changes; the backend lets go by itself when the
;;                                       window loses the keyboard. The field is #f where a system has no such thing
;;   (window-set-menu-bar! h menus)      menus: rally/private/mechanisms/menu-bar data, or #f; replaced in place
;;   (window-set-cursor! h shape)        the pointer's shape while it is over the window's content, a
;;                                       cursor.rkt name; asked for only when it changes
;;   (window-attach-accessibility! h start!) -> adapter or #f
;;       the answer is the procedure the driver hands each accessibility-update (accessibility-bridge.rkt) to,
;;       or #f when this OS has no bridge. None comes before the backend calls (start!), on the driver's thread; then the
;;       whole tree comes, before it returns or, when it is called while attaching, right after that. It is
;;       called when a client first asks, so that no tree is made for nobody (#399, #403). Actions come back as host-accessibility-action events,
;;       so they run on the driver's thread.
;;   (window-metrics h) -> host-metrics  what of the window the system covers, in points in from its edges; the field is #f where a window's content
;;                                       is all its own, as on a desktop. safe: insets that keep clear of a camera, round corners and the
;;                                       system's bars; keyboard: how much of the bottom the keyboard on the screen covers, 0 without one;
;;                                       gestures: insets in which the system takes a finger for itself. A host-metrics-changed says that any did
;;   (window-placement h) -> placement   where it is (placement.rkt), as open-window takes it back
;;   (window-to-front! h)                in front of the program's other windows, with the keyboard
;; Popups (popups: a popup-surfaces, or #f where a host has none, and then every menu stays inside its window). One is a small
;; native window of a window's, for a menu, a list or a tooltip that reaches past the window's edge. It never takes the
;; keyboard, and closes with its window. Every position is in its window's content, in points, and may lie outside it.
;;   (room h) -> (values w h)            the largest a popup of h may be
;;   (open! h anchor w h placement direction margins) -> popup     beside the rect anchor, as geom.rkt's popup-position says. The
;;                                       backend places it, on the display and not in the window, since on Wayland
;;                                       only the compositor can. It shows once it is presented.
;;                                       margins, (list left top right bottom) in whole points, is room round the w x h for the
;;                                       shadow that its frame has: it counts for no placement, may be cut by the display's
;;                                       edge, and what the pointer does over it is not the popup's
;;   (place! p anchor w h placement direction margins)    the same anew, when any of them changed
;;   (position p) -> (values x y)        where it is, without its margins; a host-popup-moved event says that it changed since
;;   (pixels! p wide high) -> (cons pointer stride) or #f     as window-pixels!; the field is #f where a backend has none
;;   (present! p frame damage)           as window-present!, with transparency; the frame is the popup's own, margins and all
;;   (close! p)
;; What the pointer does over a popup comes as its window's own host-pointer and host-wheel events, in its window's
;; points, and 'pointer-leave only when it has left the window and every popup of it.
;; Process-wide.
;;   frame-kinds                         what window-present! and present! can show besides a frame of pixels in memory, the best
;;                                       first, by the names of frame-kind (drawing/drawing-backend.rkt)
;;   (start!)  (event-evt) -> evt  (pump!) -> (listof host-event)
;;   the clipboard is a service: a clipboard.rkt clipboard in services (rally #43, #61)
;;   (choose-file! h mode title directory name filters multiple? add-ending? token)
;;       an open or save dialog that does not block: mode 'open or 'save; title, directory, name
;;       strings or #f; filters (listof (list label (listof glob))), e.g. '(("Markdown" ("*.md")));
;;       add-ending? #f: a system whose dialog adds an ending to a name without one leaves the name as it was typed;
;;       when it closes the backend posts (host-file-chosen window token paths), paths a list of
;;       path strings, or #f when cancelled
;;   (ask-choice! h message detail buttons default title token)     h #f, here and in choose-file!: over no window
;;       the OS's alert, attached to window h where the OS can, that does not block: buttons 1 to 3
;;       labels, the first the rightmost (macOS) or the affirmative one; default the index of the
;;       button Return presses, or #f; detail and title strings or #f. When it closes the backend
;;       posts (host-choice-made window token index), index 0-based, or #f when dismissed. -> a thunk that takes the
;;       alert away if it is still open, called on the interface thread; the event that this may bring is not waited for
;;   (appearance) -> system-look.rkt's value, all the desktop says of looks; changes come as host-appearance events
;;   (screens) -> (listof host-screen)   the displays, the main one (with the menu bar) first: x y, where it is
;;                                       in the desktop; w h, its size in its own points; its scale; and
;;                                       work, the rectangle of it that menu bars, docks and task bars
;;                                       leave free, from its own top left corner
;;   (window-set-fullscreen! h screen)   screen: an index into (screens): the window fills that
;;                                       display (a slide show, a presenter view); #f: it leaves full
;;                                       screen. The size change comes as a host-resize event
;; Services (rally #38): whatever else the system offers (a formatted clipboard, notifications, a print dialog) is not
;; a field here. Each is a value of a struct with prop:host-service (tree/service.rkt), and services lists the ones
;; this host has; (backend-service b pred) finds one, or #f. What a service hears from the system unasked comes back
;; as a host-call event.
;; Drag and drop with other applications, and between windows.
;;   (window-begin-drag! h data actions picture) -> whether the system has it now
;;       hands a drag that left window h to the system, while the button is held: data a drag-data, whose text and
;;       files other applications see; actions what may be done with it; picture (or #f) what goes with the
;;       pointer, or #f. When it is over the backend posts one host-drag-ended for h
;;   (window-answer-drag! h action)      one answer for each host-drag-over and host-drop of h, in order: what a drop
;;       would do now, or what the drop did; #f: nothing. The OS wants its answer inside the callback that tells of the drag, so a
;;       backend gives it the last one it was told; the pointer's next move brings a newer one
;;
;; Host events (all transparent structs; window is a handle):
;;   (make-host-pointer window type x y ...)             type: 'pointer-down 'pointer-up 'pointer-move 'pointer-leave
;;                                                       'pointer-cancel, and by keyword button clicks mods device id pressure
;;                                                       time, as input.rkt's. 'pointer-cancel: the system took a pointer that was
;;                                                       down for itself; it comes in place of the 'pointer-up, wherever it is
;;   (make-host-wheel window x y ...)                    by keyword dx dy, in wheel steps (input.rkt), mods phase time
;;   (make-host-gesture window type x y ...)             type: 'pinch 'rotate 'swipe; by keyword phase scale angle direction
;;                                                       mods time, as input.rkt's gesture-event
;;       time: when it happened by the system's own clock, in ms as current-inexact-milliseconds counts (event-clock.rkt makes the one from the
;;       other); without it, now
;;       these three may get more fields, so they are made by keyword and matched by field (base/event-struct.rkt, #360)
;;   (host-key window type key mods unshifted)           type: 'key-down 'key-up; key as input.rkt; unshifted: the
;;                                                        character the key types without Shift, or #f
;;   (host-text window type text start length)           type: 'compose (the composition so far, ""
;;                                                       ends it; start/length its selected part,
;;                                                       in chars) or 'commit
;;   (host-resize window w h scale)  (host-frame window)  (host-close window)
;;   (host-move window)                                  its place or its state is another, and its size need not be
;;   (host-focus window in?)  (host-appearance look)  (host-menu window id)
;;   (host-accessibility-action window id action arg)    an assistive technology asks for an action
;;   (host-file-chosen window token paths)               a file dialog closed (choose-file!)
;;   (host-choice-made window token index)               an alert closed (ask-choice!)
;;   (host-drag-over window x y data actions mods)       the system's drag is over the window at (x, y): data is a
;;                                                       drag-data, or 'own for the one this process handed out;
;;                                                       actions, what its source allows, in no order
;;   (host-drag-leave window)                            it has left the window, or was given up over it
;;   (host-drop window x y data actions mods)            it was dropped there; the last answer was not #f
;;   (host-drag-ended window action)                     the drag that window handed out is over; action: what the
;;                                                       other application did, or #f. After the host-drop, if any
;;   (host-popup-moved window)                           the system put a popup of it elsewhere
;;   (host-call thunk)                                   a service's (tree/service.rkt): the driver calls thunk on the
;;                                                       interface thread, as an event. Of no window
;;   (host-seen window seen?)                            nobody can see any of it now, since it is minimized or covered, or
;;                                                       somebody can again. A backend that isn't told says nothing (#430)
;;   (host-popups-dismissed window)                      the person turned to something that closes menus: the window's
;;                                                       frame, or whatever else the system closes them for. Losing the
;;                                                       keyboard is a host-focus, and need not come as this too
(require racket/contract/base (only-in ffi/unsafe cpointer?) (only-in "../../drawing/picture.rkt" picture?) (only-in "../../drawing/drawing-backend.rkt" frame?)
         "placement.rkt" "../../base/geom.rkt" "../../drawing/system-look.rkt" "../../base/cursor.rkt" "../../tree/drag.rkt" (only-in "../../mechanisms/menu-bar.rkt" menu-bar*?) (only-in "../../tree/keys.rkt" key/c)
         (only-in "../../mechanisms/input.rkt" device/c pressure/c wheel-phase/c gesture-type/c gesture-phase/c swipe-direction/c) "../../base/event-struct.rkt"
         (only-in "../../runtime/accessibility-bridge.rkt" accessibility-update?)
         (only-in "../../tree/service.rkt" host-service? find-host-service)
         (only-in "../../base/host-os.rkt" host-os/c host-os->key-os))

(define point/c real?)
(define extent/c (and/c rational? positive?))
(define least/c (and/c rational? (>=/c 0)))
(define scale/c (and/c real? positive?))
(define pixels/c (or/c #f (-> any/c exact-positive-integer? exact-positive-integer? (or/c #f (cons/c cpointer? exact-positive-integer?)))))
(define popup-placement/c (or/c 'below 'right 'pointer))
(define mods/c (listof (or/c 'shift 'control 'alt 'meta)))

(define-event-struct host-pointer (window type x y button clicks mods device id pressure time)
  #:constructor pointer #:make make-host-pointer)
(define (make-host-pointer window type x y #:button [button #f] #:clicks [clicks 1] #:mods [mods '()]
                           #:device [device 'mouse] #:id [id 0] #:pressure [pressure #f] #:time [time (current-inexact-milliseconds)])
  (pointer window type x y button clicks mods device id pressure time))
(define-event-struct host-wheel (window x y dx dy mods phase time) #:constructor wheel #:make make-host-wheel)
(define (make-host-wheel window x y #:dx [dx 0] #:dy [dy 0] #:mods [mods '()] #:phase [phase #f]
                         #:time [time (current-inexact-milliseconds)])
  (wheel window x y dx dy mods phase time))
(define-event-struct host-gesture (window type x y phase scale angle direction mods time)
  #:constructor gesture #:make make-host-gesture)
(define (make-host-gesture window type x y #:phase [phase #f] #:scale [scale 1] #:angle [angle 0]
                           #:direction [direction #f] #:mods [mods '()] #:time [time (current-inexact-milliseconds)])
  (gesture window type x y phase scale angle direction mods time))
(struct host-key (window type key mods unshifted) #:transparent)
(struct host-text (window type text start length) #:transparent)
(struct host-resize (window w h scale) #:transparent)
(struct host-move (window) #:transparent)
(struct host-frame (window) #:transparent)
(struct host-close (window) #:transparent)
(struct host-focus (window in?) #:transparent)
(struct host-appearance (look) #:transparent)
(struct host-menu (window id) #:transparent)
(struct host-accessibility-action (window id action arg) #:transparent)
(struct host-file-chosen (window token paths) #:transparent)
(struct host-choice-made (window token index) #:transparent)
(struct host-drag-over (window x y data actions mods) #:transparent)
(struct host-drag-leave (window) #:transparent)
(struct host-drop (window x y data actions mods) #:transparent)
(struct host-drag-ended (window action) #:transparent)
(struct host-popup-moved (window) #:transparent)
(struct host-popups-dismissed (window) #:transparent)
(struct host-seen (window seen?) #:transparent)
(struct host-metrics-changed (window) #:transparent)
(struct host-life (state) #:transparent)
(struct host-memory-low () #:transparent)
(struct host-call (thunk))
(struct insets (left top right bottom) #:transparent)
(struct host-metrics (safe keyboard gestures) #:transparent)
(define life/c (or/c 'active 'inactive 'background 'ending))
(struct host-screen (x y w h scale work) #:transparent)

;; What open-window is given: a window as the program wants it. width and height are its content's. x and y are its top
;; left corner in the display screen (an index into (screens)); #f is the middle; with none of the three, where the
;; system puts windows. A window given a place is brought wholly into the display's work area (fit-window).
;; maximized?: it opens so, and x to height are what it goes back to. min-width min-height: the content's, for the
;; person's resizing. owner: a window (as open-window gave it) that this one stays in front of, or #f. modal?: the owner takes
;; no input meanwhile; the driver sees to that, and a backend only tells the system, if it has a way. icon: a picture or
;; #f, where windows have icons of their own (Windows).
(struct window-options (title width height x y screen maximized? min-width min-height resizable? owner modal? icon) #:transparent)
(define (make-window-options title width height #:x [x #f] #:y [y #f] #:screen [screen #f] #:maximized? [maximized? #f]
                             #:min-width [min-width 0] #:min-height [min-height 0] #:resizable? [resizable? #t]
                             #:owner [owner #f] #:modal? [modal? #f] #:icon [icon #f])
  (window-options title width height x y screen maximized? min-width min-height resizable? owner modal? icon))
;; Whether the program said where: a backend asks the system for a place otherwise.
(define (window-options-place? o)
  (and (or (window-options-x o) (window-options-y o) (window-options-screen o)) #t))

(define (host-event? v)
  (or (host-pointer? v) (host-wheel? v) (host-gesture? v) (host-key? v) (host-text? v) (host-resize? v) (host-move? v) (host-frame? v)
      (host-close? v) (host-focus? v) (host-appearance? v) (host-menu? v) (host-accessibility-action? v)
      (host-file-chosen? v) (host-choice-made? v)
      (host-drag-over? v) (host-drag-leave? v) (host-drop? v) (host-drag-ended? v)
      (host-popup-moved? v) (host-popups-dismissed? v) (host-seen? v) (host-call? v)
      (host-metrics-changed? v) (host-life? v) (host-memory-low? v)))

(struct popup-surfaces (room open! place! position pixels! present! close!))
(define margins/c (list/c exact-nonnegative-integer? exact-nonnegative-integer? exact-nonnegative-integer? exact-nonnegative-integer?))

(struct host-capabilities (os key-os native-menu-bar?) #:transparent)
(define (make-host-capabilities #:os os #:native-menu-bar? [bar? (eq? os 'macos)])
  (host-capabilities os (host-os->key-os os) bar?))

(struct backend (name frame-kinds start! event-evt pump!
                 open-window window-pixels! window-present! window-size window-scale window-set-title! window-close!
                 window-request-frame! window-set-input-rect! window-set-input-enabled!
                 window-set-menu-bar! window-attach-accessibility!
                 appearance choose-file! ask-choice!
                 screens window-set-fullscreen!
                 window-set-cursor!
                 window-placement window-to-front!
                 window-begin-drag! window-answer-drag!
                 popups   ; a popup-surfaces, or #f
                 window-set-edited! window-set-file! window-set-dark! window-resize!
                 window-set-secure-input!
                 window-metrics    ; or #f
                 services
                 capabilities)
  #:constructor-name unchecked-backend)
(define (make-backend #:name name #:frame-kinds frame-kinds #:start! start! #:event-evt event-evt #:pump! pump!
                      #:open-window open-window #:window-pixels! [window-pixels! #f] #:window-present! window-present! #:window-size window-size
                      #:window-scale window-scale #:window-set-title! window-set-title! #:window-close! window-close!
                      #:window-request-frame! window-request-frame! #:window-set-input-rect! window-set-input-rect!
                      #:window-set-input-enabled! window-set-input-enabled! #:window-set-menu-bar! window-set-menu-bar!
                      #:window-attach-accessibility! window-attach-accessibility! #:appearance appearance
                      #:choose-file! choose-file! #:ask-choice! ask-choice! #:screens screens
                      #:window-set-fullscreen! window-set-fullscreen! #:window-set-cursor! window-set-cursor!
                      #:window-placement window-placement #:window-to-front! window-to-front!
                      #:window-begin-drag! window-begin-drag! #:window-answer-drag! window-answer-drag!
                      #:popups popups #:window-set-edited! window-set-edited! #:window-set-file! window-set-file!
                      #:window-set-dark! window-set-dark!
                      #:window-resize! window-resize! #:window-set-secure-input! window-set-secure-input! #:window-metrics [window-metrics #f]
                      #:services services #:capabilities capabilities)
  (unchecked-backend name frame-kinds start! event-evt pump!
           open-window window-pixels! window-present! window-size window-scale window-set-title! window-close!
           window-request-frame! window-set-input-rect! window-set-input-enabled!
           window-set-menu-bar! window-attach-accessibility!
           appearance choose-file! ask-choice!
           screens window-set-fullscreen!
           window-set-cursor!
           window-placement window-to-front!
           window-begin-drag! window-answer-drag!
           popups window-set-edited! window-set-file! window-set-dark! window-resize!
           window-set-secure-input! window-metrics services capabilities))
(define (backend-service b pred) (find-host-service (backend-services b) pred))

;; make-backend is the only way to make one, and it puts the contracts on what the backend holds. So every call through a field is checked, and the fields need no
;; contracts of their own, which said the same again and took 0.8 MB.
(provide
 (except-out (struct-out backend) unchecked-backend)
 (contract-out
  [make-host-pointer (->* (any/c (or/c 'pointer-down 'pointer-up 'pointer-move 'pointer-leave 'pointer-cancel) real? real?)
                          (#:button (or/c #f 'left 'middle 'right) #:clicks exact-nonnegative-integer? #:mods mods/c
                           #:device device/c #:id exact-nonnegative-integer? #:pressure pressure/c #:time real?)
                          host-pointer?)]
  [make-host-wheel (->* (any/c real? real?) (#:dx real? #:dy real? #:mods mods/c #:phase wheel-phase/c #:time real?) host-wheel?)]
  [make-host-gesture (->* (any/c gesture-type/c real? real?)
                          (#:phase gesture-phase/c #:scale (and/c real? positive?) #:angle real?
                           #:direction swipe-direction/c #:mods mods/c #:time real?)
                          host-gesture?)]
  [struct host-key ([window any/c] [type (or/c 'key-down 'key-up)] [key key/c] [mods mods/c]
                    [unshifted (or/c #f char?)])]
  [struct host-text ([window any/c] [type (or/c 'compose 'commit)] [text string?]
                     [start exact-nonnegative-integer?] [length exact-nonnegative-integer?])]
  [struct host-resize ([window any/c] [w real?] [h real?] [scale scale/c])]
  [struct host-move ([window any/c])]
  [struct host-frame ([window any/c])]
  [struct host-close ([window any/c])]
  [struct host-focus ([window any/c] [in? boolean?])]
  [struct host-appearance ([look system-look?])]
  [struct host-menu ([window any/c] [id any/c])]
  [struct host-accessibility-action ([window any/c] [id exact-integer?] [action symbol?] [arg any/c])]
  [struct host-file-chosen ([window any/c] [token any/c] [paths (or/c #f (listof string?))])]
  [struct host-choice-made ([window any/c] [token any/c] [index (or/c #f exact-nonnegative-integer?)])]
  [struct host-drag-over ([window any/c] [x real?] [y real?] [data (or/c drag-data? 'own)]
                          [actions (non-empty-listof drop-action/c)] [mods mods/c])]
  [struct host-drag-leave ([window any/c])]
  [struct host-drop ([window any/c] [x real?] [y real?] [data (or/c drag-data? 'own)]
                     [actions (non-empty-listof drop-action/c)] [mods mods/c])]
  [struct host-drag-ended ([window any/c] [action (or/c #f drop-action/c)])]
  [struct host-popup-moved ([window any/c])]
  [struct host-popups-dismissed ([window any/c])]
  [struct host-seen ([window any/c] [seen? boolean?])]
  [struct host-metrics-changed ([window any/c])]
  [struct host-life ([state life/c])]
  [struct host-memory-low ()]
  [struct insets ([left least/c] [top least/c] [right least/c] [bottom least/c])]
  [struct host-metrics ([safe insets?] [keyboard least/c] [gestures insets?])]
  [struct host-call ([thunk (-> any)])]
  [backend-service (-> backend? (-> any/c any/c) (or/c #f host-service?))]
  [struct host-screen ([x real?] [y real?] [w real?] [h real?] [scale scale/c] [work rect?])]
  [struct window-options ([title string?] [width extent/c] [height extent/c] [x (or/c #f rational?)] [y (or/c #f rational?)]
                          [screen (or/c #f exact-nonnegative-integer?)] [maximized? boolean?]
                          [min-width least/c] [min-height least/c] [resizable? boolean?] [owner any/c] [modal? boolean?]
                          [icon (or/c #f picture?)])
    #:omit-constructor]
  [make-window-options (->* (string? extent/c extent/c)
                            (#:x (or/c #f rational?) #:y (or/c #f rational?) #:screen (or/c #f exact-nonnegative-integer?)
                             #:maximized? boolean? #:min-width least/c #:min-height least/c #:resizable? boolean?
                             #:owner any/c #:modal? boolean? #:icon (or/c #f picture?))
                            window-options?)]
  [window-options-place? (-> window-options? boolean?)]
  [host-event? (-> any/c boolean?)]
  [struct popup-surfaces
    ([room (-> any/c (values extent/c extent/c))]
     [open! (-> any/c rect? extent/c extent/c popup-placement/c (or/c 'ltr 'rtl) margins/c any/c)]
     [place! (-> any/c rect? extent/c extent/c popup-placement/c (or/c 'ltr 'rtl) margins/c any)]
     [position (-> any/c (values point/c point/c))]
     [pixels! pixels/c]
     [present! (-> any/c frame? (listof rect?) any)]
     [close! (-> any/c any)])]
  [struct host-capabilities
    ([os host-os/c] [key-os (or/c 'macosx 'windows 'unix)] [native-menu-bar? boolean?])]
  [make-host-capabilities (->* (#:os host-os/c) (#:native-menu-bar? boolean?) host-capabilities?)]
  [make-backend
   (->* (#:name symbol? #:frame-kinds (listof symbol?) #:start! (-> any) #:event-evt (-> evt?)
         #:pump! (-> (listof host-event?)) #:open-window (-> window-options? any/c)
         #:window-present! (-> any/c frame? (listof rect?) any)
         #:window-size (-> any/c (values point/c point/c)) #:window-scale (-> any/c scale/c)
         #:window-set-title! (-> any/c string? any) #:window-close! (-> any/c any)
         #:window-request-frame! (-> any/c any) #:window-set-input-rect! (-> any/c (or/c #f rect?) any)
         #:window-set-input-enabled! (-> any/c boolean? any)
         #:window-set-menu-bar! (-> any/c (or/c #f menu-bar*?) any)
         #:window-attach-accessibility! (-> any/c (-> any) (or/c #f (-> accessibility-update? any)))
         #:appearance (-> system-look?)
         #:choose-file! (-> any/c (or/c 'open 'save 'folder) (or/c #f string?) (or/c #f string?) (or/c #f string?)
                            (listof (list/c string? (listof string?))) boolean? boolean? any/c any)
         #:ask-choice! (-> any/c string? (or/c #f string?) (listof string?) (or/c #f exact-nonnegative-integer?)
                           (or/c #f string?) any/c (-> any))
         #:screens (-> (listof host-screen?))
         #:window-set-fullscreen! (-> any/c (or/c #f exact-nonnegative-integer?) any)
         #:window-set-cursor! (-> any/c cursor/c any)
         #:window-placement (-> any/c placement?)
         #:window-to-front! (-> any/c any)
         #:window-begin-drag! (-> any/c drag-data? (non-empty-listof drop-action/c) (or/c #f picture?) boolean?)
         #:window-answer-drag! (-> any/c (or/c #f drop-action/c) any)
         #:popups (or/c #f popup-surfaces?)
         #:window-set-edited! (or/c #f (-> any/c boolean? any))
         #:window-set-file! (or/c #f (-> any/c (or/c #f string?) any))
         #:window-set-dark! (-> any/c boolean? any)
         #:window-resize! (-> any/c extent/c extent/c any)
         #:window-set-secure-input! (or/c #f (-> any/c boolean? any))
         #:services (listof host-service?)
         #:capabilities host-capabilities?)
        (#:window-pixels! pixels/c #:window-metrics (or/c #f (-> any/c host-metrics?)))
        backend?)]))
