#lang racket/base
;; A window opened, shown its frames and closed (layer 3, macOS only), and what belongs to the application for it: the menu bar and Quit.
(require ffi/unsafe "ffi.rkt" "app.rkt" "../native/backend.rkt" "../native/turns.rkt" "../native/frame-clock.rkt" "present.rkt"
         "accessibility.rkt" "menu.rkt" "drag.rkt" "secure-input.rkt"
         (only-in "../../drawing/drawing-backend.rkt" frame-wide frame-high frame-scale) "window-state.rkt" "text-input.rkt" "displays.rkt"
         "view.rkt" "popups.rkt")
(provide open-window window-refresh window-close! request-frame! present! set-menu-bar-for! attach-accessibility!)

(import-class NSWindow NSRunLoop)

(define-callback-class RallyWindow NSWindow
  [owner]
  [-a _BOOL (canBecomeKeyWindow) (guarded #f (not no-activate?))]
  [-a _BOOL (canBecomeMainWindow) #t]
  [-a _BOOL (windowShouldClose: [_id sender])
      (guarded #f (let ([w (owner-of self)]) (when w (queue-event! (host-close w))) #f))]
  [-a _void (windowDidResize: [_id n])
      (guarded (void)
        (define w (owner-of self))
        (when w
          (define-values (vw vh) (size-of w))
          (queue-event! (host-resize w vw vh (scale-of w)))
          ;; the person is dragging the edge: AppKit shows the new frame when this returns, so the driver
          ;; gets the time to draw the content for it, on its own thread
          (when (tell #:type _BOOL self inLiveResize)
            (define size (cons (ceiling vw) (ceiling vh)))
            (call-with-frames-at-once (window-clock w) w      ; no tick comes while AppKit waits here
              (lambda () (give-turns #:until (lambda () (or (window-closed? w) (equal? (window-shown w) size))) #:most slowest-frame))))))]
  [-a _void (windowDidChangeBackingProperties: [_id n])
      (guarded (void) (let ([w (owner-of self)])
                        (when w (define-values (vw vh) (size-of w)) (queue-event! (host-resize w vw vh (scale-of w))))))]
  [-a _void (windowDidMove: [_id n]) (guarded (void) (let ([w (owner-of self)]) (when w (queue-event! (host-move w)))))]
  ;; the person took hold of its frame: menus close, as AppKit's own do
  [-a _void (windowWillMove: [_id n]) (guarded (void) (dismiss-popups! self))]
  [-a _void (windowWillStartLiveResize: [_id n]) (guarded (void) (dismiss-popups! self))]
  ;; minimized, covered by other windows, or in another space; or no longer so
  [-a _void (windowDidChangeOcclusionState: [_id n])
      (guarded (void)
        (define w (owner-of self))
        (when w
          (define seen? (bitwise-bit-set? (tell #:type _NSUInteger self occlusionState) NSWindowOcclusionStateVisible-bit))
          (unless seen? (rest-presenter! (window-presenter w)))
          (queue-event! (host-seen w seen?))))]
  [-a _void (windowWillMiniaturize: [_id n]) (guarded (void) (dismiss-popups! self))]
  ;; its frame before a zoom or full screen, which AppKit does not tell: a program that keeps the window's place needs it
  [-a _BOOL (windowShouldZoom: [_id sender] toFrame: [_NSRect r])
      (guarded #t (let ([w (owner-of self)]) (when w (note-normal-frame! w)) #t))]
  [-a _void (windowWillEnterFullScreen: [_id n]) (guarded (void) (let ([w (owner-of self)]) (when w (note-normal-frame! w))))]
  ;; AppKit goes back to the frame the window had when it entered, which for one sent to another display is not its own
  [-a _void (windowDidExitFullScreen: [_id n])
      (guarded (void)
        (define w (owner-of self))
        (when (and w (window-sent? w))
          (set-window-sent?! w #f)
          (tellv self setFrame: #:type _NSRect (window-normal w) display: #:type _BOOL #t))
        ;; it is out of full screen only now, after the last of its new sizes was told
        (when w (define-values (vw vh) (size-of w)) (queue-event! (host-resize w vw vh (scale-of w)))))]
  [-a _void (windowDidBecomeKey: [_id n]) (guarded (void) (let ([w (owner-of self)]) (when w (secure-input-key! secure w #t) (queue-event! (host-focus w #t)))))]
  [-a _void (windowDidResignKey: [_id n]) (guarded (void) (let ([w (owner-of self)]) (when w (secure-input-key! secure w #f) (queue-event! (host-focus w #f)))))])

(define (dismiss-popups! nswin) (let ([w (owner-of nswin)]) (when w (queue-event! (host-popups-dismissed w)))))
(define NSWindowOcclusionStateVisible-bit 1)
(define slowest-frame 100)   ; ms a live resize waits for the content to follow

(define NSTitledWindowMask 1) (define NSClosableWindowMask 2) (define NSMiniaturizableWindowMask 4)

(define (open-window o)
  (with-autorelease
    (define-values (width height) (values (window-options-width o) (window-options-height o)))
    (define owner (window-options-owner o))
    (define frame (make-NSRect (make-NSPoint 0.0 0.0) (make-NSSize (exact->inexact width) (exact->inexact height))))
    (define nswin (tell (tell RallyWindow alloc)
                        initWithContentRect: #:type _NSRect frame
                        styleMask: #:type _NSUInteger (bitwise-ior NSTitledWindowMask NSClosableWindowMask
                                                                   ;; one that belongs to another goes to the Dock with it
                                                                   (if owner 0 NSMiniaturizableWindowMask)
                                                                   (if (window-options-resizable? o) NSResizableWindowMask 0))
                        backing: #:type _NSUInteger NSBackingStoreBuffered
                        defer: #:type _BOOL #f))
    (tellv nswin setReleasedWhenClosed: #:type _BOOL #f)
    (tellv nswin setDelegate: nswin)
    (tellv nswin setAcceptsMouseMovedEvents: #:type _BOOL #t)
    (tellv nswin setTitle: #:type _NSString (window-options-title o))
    (define view (add-view! nswin frame))
    (tellv nswin setContentMinSize: #:type _NSSize (make-NSSize (exact->inexact (window-options-min-width o))
                                                                (exact->inexact (window-options-min-height o))))
    (if (window-options-place? o) (place! nswin o) (tellv nswin center))
    (define link (display-link view))
    (define clock (make-frame-clock (lambda () (when link (tellv link setPaused: #:type _BOOL #f)))
                                    (lambda (w) (queue-event! (host-frame w)))
                                    #:at-latest (if link 100 16)))
    (define w (window nswin view (make-presenter view) #f #f #f #f clock link #f 'default #f #f #f #f '()))
    (accept-drags! view)
    (set-ivar! view owner w)
    (set-ivar! nswin owner w)
    (keep-window! w)
    (promote-to-gui!)
    (show! nswin)
    ;; once it is on the screen: Stage Manager moves a window as it appears, and one moved is no longer zoomed
    (when (window-options-maximized? o) (tellv nswin zoom: #f))
    (when owner (show-child! nswin (window-ns-window owner)))
    (tellv nswin makeFirstResponder: view)
    w))

;; Calls the view's rallyFrame: at each refresh of the display the window is on, in the loops AppKit runs to track the
;; mouse too, while it is not paused. A view has one from macOS 14 on; before, #f, and the clock goes by time.
(define-foundation NSRunLoopCommonModes _id)
(define (display-link view)
  (and (tell #:type _BOOL view respondsToSelector: #:type _SEL (selector displayLinkWithTarget:selector:))
       (let ([link (retain (tell view displayLinkWithTarget: view selector: #:type _SEL (selector rallyFrame:)))])
         (tellv link setPaused: #:type _BOOL #t)
         (tellv link addToRunLoop: (tell NSRunLoop mainRunLoop) forMode: NSRunLoopCommonModes)
         link)))

;; What the display link is doing: 'running, 'paused, or #f when there is none (tests)
(define (window-refresh w)
  (and (window-link w) (if (tell #:type _BOOL (window-link w) isPaused) 'paused 'running)))

(define (window-close! w)
  (unless (window-closed? w)
    (with-autorelease
      (for ([p (in-list (window-popups w))]) (popup-close! p))
      (set-window-closed?! w #t)
      (secure-input-wanted! secure w #f) (secure-input-key! secure w #f)
      (forget-window! w)
      (clock-close! (window-clock w))
      (when (window-link w) (tellv (window-link w) invalidate) (release (window-link w)))
      (when (window-accessibility w) (ax-detach! (window-accessibility w)))
      (set-ivar! (window-ns-view w) owner #f)
      (set-ivar! (window-ns-window w) owner #f)
      (define parent (tell (window-ns-window w) parentWindow))
      (define had-keyboard? (tell #:type _BOOL (window-ns-window w) isKeyWindow))
      (when parent (tellv parent removeChildWindow: (window-ns-window w)))
      (tellv (window-ns-window w) orderOut: #f)
      (tellv (window-ns-window w) close)
      (when had-keyboard? (hand-keyboard-on! parent))
      (release-presenter! (window-presenter w))
      ;; the program may hold w and ask it something, so its window goes after it
      (register-finalizer w (lambda (w)
                              (tellv (window-ns-window w) performSelectorOnMainThread: #:type _SEL (selector release)
                                     withObject: #f waitUntilDone: #:type _BOOL #f))))))

;; The keyboard goes from a window that closed to its owner, or else to the program's window used last, which is the foremost: AppKit gives it to
;; none (rally #723). parent: the owner's NSWindow, or #f
(define (hand-keyboard-on! parent)
  (define (there? nswin) (and (tell #:type _BOOL nswin isVisible) (not (tell #:type _BOOL nswin isMiniaturized))))
  (define ours (map window-ns-window windows))
  (define in-front (tell app orderedWindows))
  (define next
    (if (and parent (there? parent))
        parent
        (for*/first ([i (in-range (tell #:type _NSUInteger in-front count))]
                     [nswin (in-value (tell in-front objectAtIndex: #:type _NSUInteger i))]
                     #:when (and (for/or ([o (in-list ours)]) (ptr-equal? o nswin)) (there? nswin)))
          nswin)))
  (when next (tellv next makeKeyAndOrderFront: #f)))

;; Each window has a clock of its own, since two may be on displays that refresh at different rates.
(define (request-frame! w) (unless (window-closed? w) (clock-request! (window-clock w) w)))

;; Whole, as far as AppKit's own drawing of the layer (updateLayer) can see
(define (present! w f damage)
  (define shown? (with-autorelease (present-frame! (window-presenter w) f damage)))
  (when shown?
    (set-window-shown! w (cons (exact->inexact (/ (frame-wide f) (frame-scale f))) (exact->inexact (/ (frame-high f) (frame-scale f))))))
  shown?)

;; The menu bar is the application's, whichever window it was set for: an action comes back as a host-menu event
;; for the window that has the keyboard, or is in front, now. Its id is the action itself.
(define (set-menu-bar-for! w mb)
  (when mb (set-menu-bar! mb (lambda (action) (queue-event! (host-menu (or (keyboard-window) w) action))))))
(define (keyboard-window)
  (define ns (or (tell app keyWindow) (frontmost-window)))
  (and ns (findf (lambda (w) (ptr-equal? (window-ns-window w) ns)) windows)))

(define (attach-accessibility! w start!)
  (define b (make-ax-bridge (window-ns-view w)
                            (lambda (id action arg) (queue-event! (host-accessibility-action w id action arg)))
                            start!))
  (set-window-accessibility! w b)
  (lambda (u) (with-autorelease (ax-update! b u))))   ; whole, as far as a client asking can see

;; Quit (Command-Q, the application menu): each window gets a close, as its close box would give.
(add-quit-hook! (lambda () (for ([w (in-list windows)]) (queue-event! (host-close w)))))
