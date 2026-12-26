#lang racket/base
(#%declare #:unlimited-compile)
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
(require ffi/unsafe (only-in "../../drawing/current-backend.rkt" current-drawing-backend) (only-in "../../drawing/drawing-backend.rkt" drawing-backend-features frame-wide frame-high frame-scale)
         "ffi.rkt" "app.rkt" "present.rkt" "accessibility.rkt" "menu.rkt" "panels.rkt" "print.rkt" "drag.rkt" "pasteboard.rkt" (only-in "global-keys.rkt" cocoa-global-keys) (only-in "notifications.rkt" cocoa-notifications) (only-in "tray.rkt" cocoa-tray) (only-in "app-progress.rkt" cocoa-app-progress)
         "backdrop.rkt" (only-in "../../drawing/material.rkt" backdrop-rect backdrop-popup?)
         "../../base/geom.rkt" "../../drawing/system-look.rkt" "../../tree/drag.rkt" (only-in "../../mechanisms/input.rkt" wheel-step wheel-notch) "../native/backend.rkt" "../native/placement.rkt" "../native/turns.rkt" "../native/frame-clock.rkt"
         (only-in ffi/unsafe/custodian register-custodian-shutdown) "secure-input.rkt")
(provide cocoa-backend use-private-pasteboard! window-ns-view window-ns-window window-composition window-presented-argb
         window-present-path window-accessibility window-closed? window-cursor window-popups popup-ns-panel popup-ns-view popup-margins
         popup-presented-argb window-refresh
         start-session! session?)

(import-class NSWorkspace NSNotificationCenter NSColor NSColorSpace NSObject NSView NSWindow NSPanel NSArray NSTrackingArea NSPasteboard NSEvent NSScreen NSCursor NSRunLoop NSURL)

;; ---- a window's state -----------------------------------------------------------------------------

(struct window (ns-window ns-view presenter
                [shown #:mutable]          ; the size of the last frame presented, (cons w h) in points, or #f
                [caret #:mutable]          ; the caret (points, y down) the driver last set, or #f
                [composition #:mutable]    ; (vector text start length) or #f
                [accessibility #:mutable]  ; accessibility.rkt's bridge, or #f
                clock link                 ; native/frame-clock.rkt's clock, and the display link that ticks it, or #f
                [closed? #:mutable]
                [cursor #:mutable]         ; the pointer's shape over the view, a cursor.rkt name
                [normal #:mutable]         ; the frame to go back to, while it is zoomed or in full screen, or #f
                [sent? #:mutable]          ; whether set-fullscreen! moved it to the display it fills
                [drag-in #:mutable]        ; what the drag over it carries: a drag-data, 'own, or #f
                [answer #:mutable]         ; what the driver last answered it, or 'asked
                [popups #:mutable]))       ; newest first
;; A popup: a panel that is the window's child, so it moves and hides with it. x and y are in the window's points. The panel
;; and its view are larger by margins, on each side; the pointer over those is at a point of the window's outside the popup.
(struct popup (window ns-panel ns-view presenter [x #:mutable] [y #:mutable] [w #:mutable] [h #:mutable] [margins #:mutable] [on? #:mutable]))
(define (popup-left p) (- (popup-x p) (car (popup-margins p))))    ; the corner of its view, in the window's points
(define (popup-top p) (- (popup-y p) (cadr (popup-margins p))))
(define (popup-presented-argb p x y) (presented-argb (popup-presenter p) x y))

(define windows '())

(define (window-presented-argb h x y) (presented-argb (window-presenter h) x y))
(define (window-present-path h) (presenter-path (window-presenter h)))

(define (scale-of h) (tell #:type _CGFloat (window-ns-window h) backingScaleFactor))
(define (size-of h)
  (define r (tell #:type _NSRect (window-ns-view h) bounds))
  (values (NSSize-width (NSRect-size r)) (NSSize-height (NSRect-size r))))

;; ---- input, from the view's callbacks (atomic mode: translate, then queue) ---------------------------

(define (owner-of view) (let ([w (get-ivar view owner)]) (and w (not (window-closed? w)) w)))

;; The same for a view whose window may have closed since: the driver knows what to do with an event for that.
(define (window-of-view view) (or (owner-of view) view))

(define (event-point view e)
  (define p (tell #:type _NSPoint view convertPoint: #:type _NSPoint (tell #:type _NSPoint e locationInWindow)
                  fromView: #f))
  (define pop (popup-of view))
  (values (+ (NSPoint-x p) (if pop (popup-left pop) 0)) (+ (NSPoint-y p) (if pop (popup-top pop) 0))))
;; The popup a view is the content of, or #f for a window's own.
(define (popup-of view) (get-ivar view popup))
;; Whether a point of the window's is over its content or a popup of it.
(define (over-window? w x y)
  (define-values (vw vh) (size-of w))
  (define (in? l t rw rh) (and (<= l x) (< x (+ l rw)) (<= t y) (< y (+ t rh))))
  (or (in? 0 0 vw vh)
      (for/or ([p (in-list (window-popups w))]) (in? (popup-x p) (popup-y p) (popup-w p) (popup-h p)))))
;; The pointer goes from the window to a popup of it and back with no leave between.
(define (left view e)
  (define w (owner-of view))
  (when w
    (define-values (x y) (event-point view e))
    (unless (and (pair? (window-popups w)) (over-window? w x y)) (mouse view e 'pointer-leave #f))))
(define (event-mods e) (mods-of (tell #:type _NSUInteger e modifierFlags)))

(define (mouse view e type button)
  (define w (owner-of view))
  (when w
    (define-values (x y) (event-point view e))
    (define clicks (if (memq type '(pointer-down pointer-up)) (max 1 (tell #:type _NSInteger e clickCount)) 1))
    (queue-event! (make-host-pointer w type x y #:button button #:clicks clicks #:mods (event-mods e)))))

;; ---- drag and drop (drag.rkt; rally #16) ---------------------------------------------------------------

;; The last press or move with the left button down: a dragging session begins from the event itself.
(define held-event #f)
(define (hold-event! e) (retain e) (release held-event) (set! held-event e))

;; What the session under way allows, while there is one: a list of actions, or #f.
(define session #f)
(define (session?) (and session #t))

;; The driver hands over a drag that has left window w. It must go to AppKit while the button is held.
(define (begin-drag! w data actions picture)
  (cond
    [(or session (window-closed? w) (not held-event) (not (odd? (tell #:type _NSUInteger NSEvent pressedMouseButtons)))) #f]
    [else (start-session! w held-event data actions picture) #t]))
(define (start-session! w event data actions picture)
  (define items (drag-items data))   ; runs the program's code for a form that is made when it is wanted
  (set! session actions)
  (retain event)
  (call-on-pump!
   (lambda ()
     (guarded (end-session! w 0)
       (define-values (x y) (event-point (window-ns-view w) event))
       (begin-session! (window-ns-view w) event items picture (+ x 12) (+ y 12)))
     (release event))
   #:while (lambda () session)))
(define (end-session! w operation)
  (set! session #f)
  (tell-now! (host-drag-ended w (let ([done (mask->actions operation)]) (and (pair? done) (car done))))))

;; A drag is over the view: what a drop there would do, as an NSDragOperation. AppKit wants it now. The driver is given
;; time to say when AppKit was called by the pump, as in a session of this process; otherwise this is what it said
;; last, and AppKit asks again many times a second.
(define slowest-answer 50)   ; ms
;; AppKit may tell of a drag inside the wait for events, which queueing alone does not end.
(define (tell-now! e) (queue-event! e) (post-dummy-event))
(define (drag-over view info entered?)
  (define w (owner-of view))
  (cond
    [(not w) 0]
    [else
     (define source (tell info draggingSource))
     (when entered?
       (set-window-answer! w #f)
       (set-window-drag-in! w (if (and source (for/or ([o (in-list windows)]) (ptr-equal? (window-ns-view o) source)))
                                  'own
                                  (pasteboard-data (tell info draggingPasteboard)))))
     (define actions (mask->actions (tell #:type _NSUInteger info draggingSourceOperationMask)))
     (cond
       [(and (window-drag-in w) (pair? actions))
        (define last-answer (window-answer w))
        (set-window-answer! w 'asked)
        (tell-now! (drag-event host-drag-over w view info actions))
        (give-turns #:until (lambda () (or (window-closed? w) (not (eq? (window-answer w) 'asked)))) #:most slowest-answer)
        (when (eq? (window-answer w) 'asked) (set-window-answer! w last-answer))
        (action->operation (window-answer w))]
       [else (set-window-answer! w #f) 0])]))
(define (drag-event make w view info actions)
  (define p (tell #:type _NSPoint view convertPoint: #:type _NSPoint (tell #:type _NSPoint info draggingLocation) fromView: #f))
  (make w (NSPoint-x p) (NSPoint-y p) (window-drag-in w) actions (mods-of (tell #:type _NSUInteger NSEvent modifierFlags))))
(define (drag-left view)
  (define w (owner-of view))
  (when w (set-window-drag-in! w #f) (set-window-answer! w #f) (tell-now! (host-drag-leave w))))
(define (dropped view info)
  (define w (owner-of view))
  (define actions (mask->actions (tell #:type _NSUInteger info draggingSourceOperationMask)))
  (define taken? (and w (window-drag-in w) (window-answer w) (pair? actions)))
  (cond
    [taken?
     (define promised? (promised-files? (tell info draggingPasteboard)))
     (set-window-answer! w 'asked)
     (tell-now! (drag-event host-drop w view info actions))
     ;; a target asks for promised files in its #:on-drop, and AppKit wants that before this returns
     (when promised?
       (give-turns #:until (lambda () (or (window-closed? w) (not (eq? (window-answer w) 'asked)))) #:most slowest-drop))
     (set-window-drag-in! w #f)
     (set-window-answer! w #f)]
    [else (drag-left view)])
  (and taken? #t))
(define slowest-drop 2000)   ; ms

(define (wheel view e)
  (define w (owner-of view))
  (when w
    (define-values (x y) (event-point view e))
    ;; a wheel's deltas are notches; a trackpad's (and a Magic Mouse's), the precise ones, are points
    (define precise? (tell #:type _BOOL e hasPreciseScrollingDeltas))
    (define (steps v) (- (if precise? (/ v wheel-step) (* v wheel-notch))))
    (define dx (steps (tell #:type _CGFloat e scrollingDeltaX)))
    (define dy (steps (tell #:type _CGFloat e scrollingDeltaY)))
    (define phase (scroll-phase e))
    ;; what begins and ends a scroll is told though nothing moved
    (unless (and (zero? dx) (zero? dy) (memq phase '(#f changed momentum)))
      (queue-event! (make-host-wheel w x y #:dx dx #:dy dy #:mods (event-mods e) #:phase phase)))))

;; NSEventPhase's bits. Fingers that only rest are PhaseMayBegin (32), which is no part of a scroll.
(define PhaseBegan 1) (define PhaseStationary 2) (define PhaseChanged 4) (define PhaseEnded 8) (define PhaseCancelled 16)
(define (any-bit? n . bits) (not (zero? (bitwise-and n (apply bitwise-ior bits)))))
;; Where e is in a gesture, or #f: one that is given up ends too.
(define (phase-of e)
  (define p (tell #:type _NSUInteger e phase))
  (cond [(any-bit? p PhaseEnded PhaseCancelled) 'ended]
        [(any-bit? p PhaseBegan) 'began]
        [(any-bit? p PhaseChanged PhaseStationary) 'changed]
        [else #f]))
;; Where e is in a scroll, input.rkt's wheel-phase/c. Fingers that rested and were lifted are given up without having
;; begun, and that is no end of anything: scrolling? tells the two apart.
(define scrolling? #f)
(define (scroll-phase e)
  (define after (tell #:type _NSUInteger e momentumPhase))
  (cond [(any-bit? after PhaseEnded PhaseCancelled) 'momentum-ended]
        [(not (zero? after)) 'momentum]
        [else (define phase (phase-of e))
              (define was? scrolling?)
              (when phase (set! scrolling? (not (eq? phase 'ended))))
              (and (or was? (not (eq? phase 'ended))) phase)]))

;; AppKit says how much each event changes: a part to add to the scale, and degrees, counterclockwise.
(define (gesture view e type #:phase [phase #f] #:scale [scale 1] #:angle [angle 0] #:direction [direction #f])
  (define w (owner-of view))
  (when w
    (define-values (x y) (event-point view e))
    (queue-event! (make-host-gesture w type x y #:phase phase #:scale scale #:angle angle #:direction direction
                                     #:mods (event-mods e)))))
(define least-scale 0.01)   ; a scale is never 0 or less
(define (pinched view e)
  (gesture view e 'pinch #:phase (phase-of e) #:scale (max least-scale (+ 1.0 (tell #:type _CGFloat e magnification)))))
(define (rotated view e) (gesture view e 'rotate #:phase (phase-of e) #:angle (- (tell #:type _float e rotation))))
(define (swiped view e)
  (define dx (tell #:type _CGFloat e deltaX))
  (define dy (tell #:type _CGFloat e deltaY))
  (define direction (cond [(positive? dx) 'left] [(negative? dx) 'right] [(positive? dy) 'up] [(negative? dy) 'down] [else #f]))
  (when direction (gesture view e 'swipe #:direction direction)))

;; ---- keys and the input method ----------------------------------------------------------------------
;; A key that types (no Command or Control, not a named key), and every key while a composition is
;; in progress, goes through the input method ([view interpretKeyEvents:]), which answers with
;; insertText: (text: an ordinary key's character, a dead key's letter, a conversion's result),
;; setMarkedText: (the composition so far, which the text field draws inline) or
;; doCommandBySelector: (not text: delivered as the key it was). Other keys go straight to Rally.

(define current-key #f) ; the key event being interpreted

(define (composing? view) (let ([w (owner-of view)]) (and w (window-composition w) #t)))

(define (key-down view e)
  (define mods (event-mods e))
  (cond
    [(or (composing? view)
         (and (null? (remq 'shift (remq 'alt mods))) (not (mac-key->rally (tell #:type _ushort e keyCode)))))
     (set! current-key e)
     (tellv view interpretKeyEvents: (tell NSArray arrayWithObject: e))
     (set! current-key #f)]
    [else (key view e 'key-down)]))

;; e as Rally's key: a named key, the character typed, or (with Command or Control) the key's own
;; character, so Command-Shift-Z is z with shift. A key with Shift also says what it types without it, in the
;; layout in use, so Shift-Command-7 is heard as that whatever Shift makes the 7.
(define (key view e type)
  (define w (owner-of view))
  (when w
    (define mods (event-mods e))
    (define named (mac-key->rally (tell #:type _ushort e keyCode)))
    (define (one s) (and (string? s) (= 1 (string-length s)) (string-ref s 0)))
    (define k (cond [named named]
                    [(or (memq 'control mods) (memq 'meta mods))
                     (let ([c (one (tell #:type _NSString e charactersIgnoringModifiers))]) (and c (char-downcase c)))]
                    [else (one (tell #:type _NSString e characters))]))
    (define unshifted
      (and (not named) (memq 'shift mods)
           (one (tell #:type _NSString e charactersByApplyingModifiers: #:type _NSUInteger 0))))
    (when k (queue-event! (host-key w type k mods unshifted)))))

(define (set-composition! view text start len)
  (define w (owner-of view))
  (when w
    (set-window-composition! w (and (positive? (string-length text)) (vector text start len)))
    (queue-event! (host-text w 'compose text start len))))

(define (insert-text! view s)
  (define w (owner-of view))
  (when w
    (define had? (and (window-composition w) #t))
    (set-window-composition! w #f)
    (define e current-key)
    (cond
      ;; an ordinary key: its own key-down, so key bindings see it
      [(and e (not had?) (= 1 (string-length s)) (equal? s (tell #:type _NSString e characters)))
       (key view e 'key-down)]
      [(or had? (positive? (string-length s))) (queue-event! (host-text w 'commit s 0 0))]
      [else (void)])))

;; The input method's ranges count UTF-16 units; Racket strings count characters.
(define (char-units c) (if (> (char->integer c) #xFFFF) 2 1))
(define (utf16-length s) (for/sum ([c (in-string s)]) (char-units c)))
(define (utf16->index s u)
  (let loop ([k 0] [at 0])
    (if (or (>= k (string-length s)) (>= at u)) k (loop (add1 k) (+ at (char-units (string-ref s k)))))))

(import-protocol NSTextInputClient)

(define zero-rect (make-NSRect (make-NSPoint 0.0 0.0) (make-NSSize 0.0 0.0)))

;; The content of a window and of each of its popups: owner is the window for both, and popup the popup or #f.
(define-callback-class RallyView NSView
  #:protocols (NSTextInputClient)
  [owner popup]
  [-a _BOOL (isFlipped) #t]
  [-a _BOOL (acceptsFirstResponder) #t]
  [-a _BOOL (acceptsFirstMouse: [_id e]) #t]
  [-a _BOOL (wantsUpdateLayer) #t]
  [-a _void (updateLayer) (guarded (void) (let ([w (owner-of self)])
                                          (when w (refresh-layer! (if popup (popup-presenter popup) (window-presenter w))))))]
  [-a _void (mouseDown: [_id e]) (guarded (void) (hold-event! e) (mouse self e 'pointer-down 'left))]
  [-a _void (mouseUp: [_id e]) (guarded (void) (mouse self e 'pointer-up 'left))]
  [-a _void (mouseDragged: [_id e]) (guarded (void) (hold-event! e) (mouse self e 'pointer-move 'left))]
  [-a _void (mouseMoved: [_id e]) (guarded (void) (mouse self e 'pointer-move #f))]
  [-a _void (mouseExited: [_id e]) (guarded (void) (left self e))]
  [-a _void (rightMouseDown: [_id e]) (guarded (void) (mouse self e 'pointer-down 'right))]
  [-a _void (rightMouseUp: [_id e]) (guarded (void) (mouse self e 'pointer-up 'right))]
  [-a _void (rightMouseDragged: [_id e]) (guarded (void) (mouse self e 'pointer-move 'right))]
  [-a _void (otherMouseDown: [_id e]) (guarded (void) (mouse self e 'pointer-down 'middle))]
  [-a _void (otherMouseUp: [_id e]) (guarded (void) (mouse self e 'pointer-up 'middle))]
  [-a _void (resetCursorRects)
      (guarded (void)
        (define w (owner-of self))
        (when w (tellv self addCursorRect: #:type _NSRect (tell #:type _NSRect self visibleRect) cursor: (ns-cursor (window-cursor w)))))]
  [-a _void (scrollWheel: [_id e]) (guarded (void) (wheel self e))]
  [-a _void (magnifyWithEvent: [_id e]) (guarded (void) (pinched self e))]
  [-a _void (rotateWithEvent: [_id e]) (guarded (void) (rotated self e))]
  [-a _void (swipeWithEvent: [_id e]) (guarded (void) (swiped self e))]
  [-a _void (keyDown: [_id e]) (guarded (void) (key-down self e))]
  [-a _void (keyUp: [_id e]) (guarded (void) (key self e 'key-up))]
  ;; NSDraggingDestination: a drag from another application comes while Racket waits for events
  [-a #:while-waiting _NSUInteger (draggingEntered: [_id info]) (guarded 0 (drag-over self info #t))]
  [-a #:while-waiting _NSUInteger (draggingUpdated: [_id info]) (guarded 0 (drag-over self info #f))]
  [-a #:while-waiting _void (draggingExited: [_id info]) (guarded (void) (drag-left self))]
  [-a #:while-waiting _BOOL (performDragOperation: [_id info]) (guarded #f (dropped self info))]
  ;; NSDraggingSource
  [-a #:while-waiting _NSUInteger (draggingSession: [_id s] sourceOperationMaskForDraggingContext: [_NSInteger context])
      (guarded 0 (actions->mask (or session '())))]
  [-a #:while-waiting _void (draggingSession: [_id s] endedAtPoint: [_NSPoint p] operation: [_NSUInteger operation])
      (guarded (void) (when session (end-session! (window-of-view self) operation)))]
  [-a #:while-waiting _void (rallyFrame: [_id link])
      (guarded (void)
        (tellv link setPaused: #:type _BOOL #t)     ; the clock starts it again when a frame was wanted
        (define w (owner-of self))
        (when w
          (clock-tick! (window-clock w))
          (post-dummy-event)))]                     ; ends the wait, so that the driver gets the frame
  ;; NSTextInputClient
  [-a _void (insertText: [_id s] replacementRange: [_NSRange r])
      (guarded (void) (insert-text! self (or (ns->string s) "")))]
  [-a _void (setMarkedText: [_id s] selectedRange: [_NSRange sel] replacementRange: [_NSRange r])
      (guarded (void)
        (define t (or (ns->string s) ""))
        (define start (utf16->index t (NSRange-location sel)))
        (define end (utf16->index t (+ (NSRange-location sel) (NSRange-length sel))))
        (set-composition! self t start (- end start)))]
  [-a _void (unmarkText) (guarded (void) (when (composing? self) (set-composition! self "" 0 0)))]
  [-a _BOOL (hasMarkedText) (guarded #f (composing? self))]
  [-a _NSRange (markedRange)
      (guarded (make-NSRange NSNotFound 0)
        (define c (let ([w (owner-of self)]) (and w (window-composition w))))
        (if c (make-NSRange 0 (utf16-length (vector-ref c 0))) (make-NSRange NSNotFound 0)))]
  [-a _NSRange (selectedRange)
      (guarded (make-NSRange 0 0)
        (define c (let ([w (owner-of self)]) (and w (window-composition w))))
        (if c
            (let ([t (vector-ref c 0)] [s (vector-ref c 1)] [n (vector-ref c 2)])
              (make-NSRange (utf16-length (substring t 0 s)) (utf16-length (substring t s (+ s n)))))
            (make-NSRange 0 0)))]
  [-a _id (validAttributesForMarkedText) (guarded #f (tell NSArray array))]
  [-a _id (attributedSubstringForProposedRange: [_NSRange r] actualRange: [_pointer ar]) #f]
  [-a _NSUInteger (characterIndexForPoint: [_NSPoint p]) NSNotFound]
  [-a _NSRect (firstRectForCharacterRange: [_NSRange r] actualRange: [_pointer ar])
      ;; the caret the driver last set (view points, y down) -> the screen (y up), for the candidates
      (guarded zero-rect
        (define w (owner-of self))
        (define c (and w (window-caret w)))
        (define-values (x y cw ch) (if c (values (rect-x c) (rect-y c) (rect-w c) (rect-h c)) (values 0 0 1 16)))
        (define in-win (tell #:type _NSPoint self convertPoint: #:type _NSPoint
                             (make-NSPoint (exact->inexact x) (exact->inexact (+ y ch))) toView: #f))
        (define r (make-NSRect in-win (make-NSSize (exact->inexact (max 1 cw)) (exact->inexact ch))))
        (define nswin (tell self window))
        (if nswin (tell #:type _NSRect nswin convertRectToScreen: #:type _NSRect r) r))]
  [-a _void (doCommandBySelector: [_SEL sel])
      (guarded (void) (when current-key (key self current-key 'key-down)))]
  ;; accessibility: the view is the window's container; its children are Rally's nodes
  [-a _id (accessibilityChildren)
      (guarded #f (let ([w (owner-of self)]) (and w (not popup) (window-accessibility w) (ax-children (window-accessibility w)))))]
  [-a _id (accessibilityFocusedUIElement)
      (guarded #f (let ([w (owner-of self)]) (and w (window-accessibility w) (ax-focused (window-accessibility w)))))]
  [-a _id (accessibilityHitTest: [_NSPoint p])
      (guarded #f (let ([w (owner-of self)]) (and w (window-accessibility w) (ax-hit (window-accessibility w) p))))]
  [-a _BOOL (isAccessibilityElement) #f])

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
(define slowest-frame 100)   ; ms a live resize waits for the content to follow

;; ---- the backend's operations ---------------------------------------------------------------------

(define NSTitledWindowMask 1) (define NSClosableWindowMask 2) (define NSMiniaturizableWindowMask 4)
(define NSResizableWindowMask 8) (define NSBackingStoreBuffered 2)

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
    (set! windows (cons w windows))
    (promote-to-gui!)
    (show! nswin)
    ;; once it is on the screen: Stage Manager moves a window as it appears, and one moved is no longer zoomed
    (when (window-options-maximized? o) (tellv nswin zoom: #f))
    (when owner (show-child! nswin (window-ns-window owner)))
    (tellv nswin makeFirstResponder: view)
    w))
;; A RallyView as nswin's content.
(define (add-view! nswin frame)
  (define view (tell (tell RallyView alloc) initWithFrame: #:type _NSRect frame))
  (tellv view setWantsLayer: #:type _BOOL #t)
  (tellv view setLayerContentsPlacement: #:type _NSInteger 11)    ; top left: no stretching while resizing
  (tellv view setLayerContentsRedrawPolicy: #:type _NSInteger 2)  ; on setNeedsDisplay
  (tellv nswin setContentView: view)
  (tellv view release)
  (define ta (tell (tell NSTrackingArea alloc)
                   initWithRect: #:type _NSRect zero-rect
                   options: #:type _NSUInteger (bitwise-ior #x01 #x02 #x80 #x200) ; entered/exited, moved, always, visible rect
                   owner: view userInfo: #f))
  (tellv view addTrackingArea: ta)
  (tellv ta release)
  view)
;; Its frame's corner stays, unless the window would leave the display's work area.
(define (resize! w cw ch)
  (unless (window-closed? w)
    (with-autorelease
      (define nswin (window-ns-window w))
      (define p (window-place w))
      (define least (tell #:type _NSSize nswin contentMinSize))
      (define all (ns-screens))
      (define i (for/first ([sc (in-list all)] [i (in-naturals)]
                            #:when (let-values ([(x y) (screen-corner sc (car all))])
                                     (and (= x (rect-x (placement-screen p))) (= y (rect-y (placement-screen p))))))
                  i))
      (place! nswin (make-window-options "" cw ch #:x (placement-x p) #:y (placement-y p) #:screen (or i 0)
                                         #:min-width (NSSize-width least) #:min-height (NSSize-height least))))))
(define (to-front! w)
  (unless (window-closed? w) (with-autorelease (show! (window-ns-window w)))))

;; AppKit's y goes up from the main display's bottom left; a place is from its own display's top left, y down.
(define (place! nswin o)
  (define sc (list-ref (ns-screens) (or (window-options-screen o) 0)))
  (define s (tell #:type _NSRect sc frame))
  (define content (make-NSRect (make-NSPoint 0.0 0.0) (make-NSSize 100.0 100.0)))
  (define framed (NSRect-size (tell #:type _NSRect nswin frameRectForContentRect: #:type _NSRect content)))
  (define-values (fw fh) (values (- (NSSize-width framed) 100) (- (NSSize-height framed) 100)))
  (define-values (x y w h)
    (fit-window (window-options-x o) (window-options-y o) (window-options-width o) (window-options-height o) (work-area sc)
                #:frame-width fw #:frame-height fh
                #:min-width (window-options-min-width o) #:min-height (window-options-min-height o)))
  (define-values (left top) (values (+ (NSPoint-x (NSRect-origin s)) x)
                                    (- (+ (NSPoint-y (NSRect-origin s)) (NSSize-height (NSRect-size s))) y)))
  (tellv nswin setFrame: #:type _NSRect (make-NSRect (make-NSPoint (exact->inexact left) (exact->inexact (- top h fh)))
                                                     (make-NSSize (exact->inexact (+ w fw)) (exact->inexact (+ h fh))))
         display: #:type _BOOL #f))

;; A window without the resizing edge is zoomed for ever, as AppKit sees it.
(define (zoomed? nswin)
  (and (not (zero? (bitwise-and (tell #:type _NSUInteger nswin styleMask) NSResizableWindowMask)))
       (tell #:type _BOOL nswin isZoomed)))
(define (note-normal-frame! w)
  (define nswin (window-ns-window w))
  (unless (or (window-sent? w) (fullscreen? nswin) (zoomed? nswin))
    (set-window-normal! w (tell #:type _NSRect nswin frame))))
(define (window-place w)
  (with-autorelease
    (define nswin (window-ns-window w))
    (define state (cond [(fullscreen? nswin) 'fullscreen] [(zoomed? nswin) 'maximized] [else 'normal]))
    (define f (or (and (not (eq? state 'normal)) (window-normal w)) (tell #:type _NSRect nswin frame)))
    (define content (NSRect-size (tell #:type _NSRect nswin contentRectForFrameRect: #:type _NSRect f)))
    (define all (ns-screens))
    (define (holds? sc)   ; the frame's middle
      (define r (tell #:type _NSRect sc frame))
      (define-values (x y) (values (+ (NSPoint-x (NSRect-origin f)) (/ (NSSize-width (NSRect-size f)) 2))
                                   (+ (NSPoint-y (NSRect-origin f)) (/ (NSSize-height (NSRect-size f)) 2))))
      (and (<= 0 (- x (NSPoint-x (NSRect-origin r))) (NSSize-width (NSRect-size r)))
           (<= 0 (- y (NSPoint-y (NSRect-origin r))) (NSSize-height (NSRect-size r)))))
    (define sc (or (findf holds? all) (car all)))
    (define s (tell #:type _NSRect sc frame))
    (define-values (dx dy) (screen-corner sc (car all)))
    (placement (rect dx dy (NSSize-width (NSRect-size s)) (NSSize-height (NSRect-size s)))
               (- (NSPoint-x (NSRect-origin f)) (NSPoint-x (NSRect-origin s)))
               (- (+ (NSPoint-y (NSRect-origin s)) (NSSize-height (NSRect-size s)))
                  (+ (NSPoint-y (NSRect-origin f)) (NSSize-height (NSRect-size f))))
               (NSSize-width content) (NSSize-height content) state)))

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
      (set! windows (remq w windows))
      (clock-close! (window-clock w))
      (when (window-link w) (tellv (window-link w) invalidate) (release (window-link w)))
      (when (window-accessibility w) (ax-detach! (window-accessibility w)))
      (set-ivar! (window-ns-view w) owner #f)
      (set-ivar! (window-ns-window w) owner #f)
      (define parent (tell (window-ns-window w) parentWindow))
      (when parent (tellv parent removeChildWindow: (window-ns-window w)))
      (tellv (window-ns-window w) orderOut: #f)
      (tellv (window-ns-window w) close)
      (release-presenter! (window-presenter w))
      ;; the program may hold w and ask it something, so its window goes after it
      (register-finalizer w (lambda (w)
                              (tellv (window-ns-window w) performSelectorOnMainThread: #:type _SEL (selector release)
                                     withObject: #f waitUntilDone: #:type _BOOL #f))))))

;; ---- popups ----------------------------------------------------------------------------------------

(define NSWindowStyleMaskNonactivatingPanel (arithmetic-shift 1 7))

;; What is free of the window's display, in the window's points.
(define (room-around w)
  (define nswin (window-ns-window w))
  (define sc (or (tell nswin screen) (car (ns-screens))))
  (define f (tell #:type _NSRect sc visibleFrame))
  (define o (on-screen w 0 0))
  (rect (- (NSPoint-x (NSRect-origin f)) (NSPoint-x o))
        (- (NSPoint-y o) (+ (NSPoint-y (NSRect-origin f)) (NSSize-height (NSRect-size f))))
        (NSSize-width (NSRect-size f)) (NSSize-height (NSRect-size f))))
;; A point of the window's on the screen, whose y goes up.
(define (on-screen w x y)
  (define in-window (tell #:type _NSPoint (window-ns-view w) convertPoint: #:type _NSPoint
                          (make-NSPoint (exact->inexact x) (exact->inexact y)) toView: #f))
  (tell #:type _NSPoint (window-ns-window w) convertPointToScreen: #:type _NSPoint in-window))

(define (popup-room w)
  (with-autorelease (let ([r (room-around w)]) (values (rect-w r) (rect-h r)))))

;; It takes neither the keyboard nor the application's activation, and is shown with its first frame.
(define (popup-open! w anchor pw ph placement direction margins)
  (with-autorelease
    (define frame (make-NSRect (make-NSPoint 0.0 0.0) (make-NSSize (exact->inexact pw) (exact->inexact ph))))
    (define panel (tell (tell NSPanel alloc)
                        initWithContentRect: #:type _NSRect frame
                        styleMask: #:type _NSUInteger NSWindowStyleMaskNonactivatingPanel   ; and no title: borderless
                        backing: #:type _NSUInteger NSBackingStoreBuffered
                        defer: #:type _BOOL #f))
    (tellv panel setReleasedWhenClosed: #:type _BOOL #f)
    (tellv panel setOpaque: #:type _BOOL #f)
    (tellv panel setBackgroundColor: (tell NSColor clearColor))
    (tellv panel setHasShadow: #:type _BOOL #f)
    (tellv panel setHidesOnDeactivate: #:type _BOOL #f)
    (tellv panel setMovable: #:type _BOOL #f)
    (tellv panel setAcceptsMouseMovedEvents: #:type _BOOL #t)
    (define view (add-view! panel frame))
    (define p (popup w panel view (make-presenter view) 0 0 pw ph margins #f))
    (set-ivar! view owner w)
    (set-ivar! view popup p)
    (set-window-popups! w (cons p (window-popups w)))
    (popup-place! p anchor pw ph placement direction margins)
    p))
(define (popup-place! p anchor pw ph placement direction margins)
  (with-autorelease
    (define w (popup-window p))
    (define-values (x y) (popup-position anchor pw ph (room-around w) #:placement placement #:direction direction))
    (set-popup-x! p x) (set-popup-y! p y) (set-popup-w! p pw) (set-popup-h! p ph) (set-popup-margins! p margins)
    (define-values (left top right bottom) (apply values margins))
    (define corner (on-screen w (- x left) (+ y ph bottom)))
    (tellv (popup-ns-panel p) setFrame: #:type _NSRect
           (make-NSRect corner (make-NSSize (exact->inexact (+ pw left right)) (exact->inexact (+ ph top bottom)))) display: #:type _BOOL #f)))
(define (popup-present! p f damage)
  (with-autorelease
    (define shown? (present-frame! (popup-presenter p) f damage))
    (unless (or (popup-on? p) (not shown?))
      (set-popup-on?! p #t)
      (show-child! (popup-ns-panel p) (window-ns-window (popup-window p))))
    shown?))
(define (popup-close! p)
  (define w (popup-window p))
  (when (memq p (window-popups w))
    (with-autorelease
      (set-window-popups! w (remq p (window-popups w)))
      (set-ivar! (popup-ns-view p) owner #f)
      (define panel (popup-ns-panel p))
      (when (popup-on? p) (tellv (window-ns-window w) removeChildWindow: panel))
      (tellv panel orderOut: #f)
      (tellv panel close)
      (release-presenter! (popup-presenter p))
      (tellv panel release))))

;; What a backdrop of w's lies behind: the window, or the popup that holds the middle of it.
(define (place-of-backdrop w b)
  (define r (backdrop-rect b))
  (define-values (mx my) (values (+ (rect-x r) (/ (rect-w r) 2)) (+ (rect-y r) (/ (rect-h r) 2))))
  (define p
    (and (backdrop-popup? b)
         (findf (lambda (p) (rect-contains? (rect (popup-x p) (popup-y p) (popup-w p) (popup-h p)) mx my)) (window-popups w))))
  (cond [p (values (popup-ns-panel p) (popup-ns-view p) (popup-left p) (popup-top p))]
        [(or (window-closed? w) (backdrop-popup? b)) (values #f #f #f #f)]
        [else (values (window-ns-window w) (window-ns-view w) 0 0)]))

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


;; What the Mac says of looks (system-look.rkt). It has no setting for the text of all applications. Its interface font,
;; San Francisco, goes by a name that only CoreText knows, so a backend that draws with CoreText's fonts has it, as Skia
;; does; with another the theme's own is used (rally #305).
(define system-font-name ".AppleSystemUIFont")
(define (interface-font)
  (and (memq 'system-font (drawing-backend-features (current-drawing-backend))) system-font-name))
(define (appearance)
  (with-autorelease
    (define name (tell #:type _NSString (tell app effectiveAppearance) name))
    (define workspace (tell NSWorkspace sharedWorkspace))
    (make-system-look #:scheme (if (and name (regexp-match? #rx"Dark" name)) 'dark 'light)
                      #:high-contrast? (tell #:type _BOOL workspace accessibilityDisplayShouldIncreaseContrast)
                      #:reduced-motion? (tell #:type _BOOL workspace accessibilityDisplayShouldReduceMotion)
                      #:reduced-transparency? (tell #:type _BOOL workspace accessibilityDisplayShouldReduceTransparency)
                      #:font-face (interface-font)
                      #:accent (accent-color))))
(define (accent-color)
  (define c (tell (tell NSColor controlAccentColor) colorUsingColorSpace: (tell NSColorSpace sRGBColorSpace)))
  (and c (unit-rgb->hex (tell #:type _CGFloat c redComponent) (tell #:type _CGFloat c greenComponent)
                        (tell #:type _CGFloat c blueComponent))))

;; Any of it changing becomes one host-appearance event: NSApp's effectiveAppearance is observed (key-value observing),
;; and the accent colour and the display options for accessibility come as notifications.
(define-callback-class RallyAppearanceObserver NSObject
  [last]
  [-a _void (observeValueForKeyPath: [_id path] ofObject: [_id obj] change: [_id change] context: [_pointer ctx])
      (guarded (void) (look-again! self))]
  [-a _void (rallyLookChanged: [_id notification])
      (guarded (void) (look-again! self))])
(define (look-again! observer)
  (define now (appearance))
  (unless (equal? now (get-ivar observer last))
    (set-ivar! observer last now)
    (queue-event! (host-appearance now))))
(define appearance-observer #f)
(define (observe-appearance!)
  (unless appearance-observer
    (with-autorelease
      (define o (tell (tell RallyAppearanceObserver alloc) init))
      (set-ivar! o last (appearance))
      (set! appearance-observer o)
      (tellv app addObserver: o forKeyPath: #:type _NSString "effectiveAppearance"
             options: #:type _NSUInteger 1 context: #:type _pointer #f)
      (define (hear! center name)
        (tellv center addObserver: o selector: #:type _SEL (selector rallyLookChanged:) name: #:type _NSString name object: #f))
      (hear! (tell NSNotificationCenter defaultCenter) "NSSystemColorsDidChangeNotification")
      (hear! (tell (tell NSWorkspace sharedWorkspace) notificationCenter)
             "NSWorkspaceAccessibilityDisplayOptionsDidChangeNotification"))))

;; Alerts, as a sheet on the window: the answer comes back as a host-choice-made event.
;; With no window it is one of its own, and an application whose first window that is comes to the front.
(define (ask-choice! w message detail buttons default title token)
  (unless w (promote-to-gui!))
  (begin-alert! (and w (not (window-closed? w)) (window-ns-window w)) message detail buttons default
                (lambda (i) (queue-event! (host-choice-made w token i)))))

;; Open and save panels, as a sheet on the window: the paths come back as a host-file-chosen event.
(define (choose-file! w mode title directory name filters multiple? token)
  (unless w (promote-to-gui!))
  (begin-file-panel! (and w (not (window-closed? w)) (window-ns-window w))
                     mode title directory name filters multiple?
                     (lambda (paths) (queue-event! (host-file-chosen w token paths)))))

;; ---- displays and full screen ---------------------------------------------------------------------

;; NSScreen's screens, the one with the menu bar first; AppKit's frames are y-up from the main
;; screen's bottom left, the desktop's coordinates here y-down from its top left.
(define (ns-screens)
  (define arr (tell NSScreen screens))
  (for/list ([i (in-range (tell #:type _NSUInteger arr count))])
    (tell arr objectAtIndex: #:type _NSUInteger i)))

(define (screens)
  (with-autorelease
    (define all (ns-screens))
    (for/list ([sc (in-list all)])
      (define z (NSRect-size (tell #:type _NSRect sc frame)))
      (define-values (x y) (screen-corner sc (car all)))
      (host-screen x y (NSSize-width z) (NSSize-height z) (tell #:type _CGFloat sc backingScaleFactor) (work-area sc)))))
;; A display's top left corner in the desktop, y down from the main one's.
(define (screen-corner sc main)
  (define r (tell #:type _NSRect sc frame))
  (define main-h (NSSize-height (NSRect-size (tell #:type _NSRect main frame))))
  (values (NSPoint-x (NSRect-origin r)) (- main-h (+ (NSPoint-y (NSRect-origin r)) (NSSize-height (NSRect-size r))))))
;; What the menu bar and the Dock leave of it, from its top left corner, y down.
(define (work-area sc)
  (define r (tell #:type _NSRect sc frame))
  (define v (tell #:type _NSRect sc visibleFrame))
  (define (top q) (+ (NSPoint-y (NSRect-origin q)) (NSSize-height (NSRect-size q))))
  (rect (- (NSPoint-x (NSRect-origin v)) (NSPoint-x (NSRect-origin r))) (- (top r) (top v))
        (NSSize-width (NSRect-size v)) (NSSize-height (NSRect-size v))))

(define NSWindowStyleMaskFullScreen (arithmetic-shift 1 14))
(define NSWindowCollectionBehaviorFullScreenPrimary (arithmetic-shift 1 7))
(define (fullscreen? nsw) (not (zero? (bitwise-and (tell #:type _NSUInteger nsw styleMask) NSWindowStyleMaskFullScreen))))

;; Full screen as AppKit does it (the window gets a Space of its own on that display): the window
;; moves to the display first, since toggleFullScreen: fills the display the window is on.
(define (set-fullscreen! w i)
  (with-autorelease
    (define nsw (window-ns-window w))
    (cond
      [i
       (define sc (list-ref (ns-screens) i))
       (note-normal-frame! w)
       (when (fullscreen? nsw) (tellv nsw toggleFullScreen: #:type _pointer #f))
       (set-window-sent?! w #t)
       (tellv nsw setCollectionBehavior: #:type _NSUInteger
              (bitwise-ior (tell #:type _NSUInteger nsw collectionBehavior) NSWindowCollectionBehaviorFullScreenPrimary))
       (tellv nsw setFrame: #:type _NSRect (tell #:type _NSRect sc visibleFrame) display: #:type _BOOL #t)
       (tellv nsw toggleFullScreen: #:type _pointer #f)]
      [(fullscreen? nsw) (tellv nsw toggleFullScreen: #:type _pointer #f)])))

;; The pointer's shape: the whole view is one cursor rectangle, so AppKit keeps it while the window is key and gives
;; the arrow back outside. It looks at the rectangles again only later, and not during a drag, so a shape that
;; changes under the pointer is also set at once.
(define (set-cursor! w shape)
  (with-autorelease
    (define nsw (window-ns-window w)) (define view (window-ns-view w))
    (set-window-cursor! w shape)
    (tellv nsw invalidateCursorRectsForView: view)
    (define p (tell #:type _NSPoint view convertPoint: #:type _NSPoint (tell #:type _NSPoint nsw mouseLocationOutsideOfEventStream)
                    fromView: #f))
    (when (and (tell #:type _BOOL nsw isKeyWindow) (over-window? w (NSPoint-x p) (NSPoint-y p)))
      (tellv (ns-cursor shape) set))))
;; macOS 15 has cursors for columns and rows; before it, the ones for resizing.
(define (ns-cursor shape)
  (define-syntax-rule (newer sel old)
    (if (tell #:type _BOOL NSCursor respondsToSelector: #:type _SEL (selector sel)) (tell NSCursor sel) (tell NSCursor old)))
  (case shape
    [(text) (tell NSCursor IBeamCursor)]
    [(pointer) (tell NSCursor pointingHandCursor)]
    [(col-resize) (newer columnResizeCursor resizeLeftRightCursor)]
    [(row-resize) (newer rowResizeCursor resizeUpDownCursor)]
    [(crosshair) (tell NSCursor crosshairCursor)]
    [(grab) (tell NSCursor openHandCursor)]
    [(grabbing) (tell NSCursor closedHandCursor)]
    [(not-allowed) (tell NSCursor operationNotAllowedCursor)]
    [else (tell NSCursor arrowCursor)]))

;; Quit (Command-Q, the application menu): each window gets a close, as its close box would give.
(add-quit-hook! (lambda () (for ([w (in-list windows)]) (queue-event! (host-close w)))))

;; Every typing key goes through the input method anyway; what ends with a field is its composition.
(define (set-input-enabled! w on?)
  (when (and (not on?) (not (window-closed? w)) (window-composition w))
    (set-window-composition! w #f)
    (with-autorelease (tellv (tell (window-ns-view w) inputContext) discardMarkedText))))

;; ---- passwords -----------------------------------------------------------------------------------------

(define-carbon EnableSecureEventInput (_fun -> _int32))
(define-carbon DisableSecureEventInput (_fun -> _int32))
(define secure (make-secure-input EnableSecureEventInput DisableSecureEventInput))
(add-active-hook! (lambda (on?) (secure-input-active! secure on?)))
(void (register-custodian-shutdown secure secure-input-off! #:at-exit? #t))

;; As AppKit's own password field: other programs do not see the keys, and only keyboards that type letters as they are
;; can be chosen, not an input method, which shows what is typed.
(define-appkit NSAllRomanInputSourcesLocaleIdentifier _id)
(define (set-secure-input! w on?)
  (unless (window-closed? w)
    (secure-input-wanted! secure w on?)
    (with-autorelease
      (tellv (tell (window-ns-view w) inputContext) setAllowedInputSourceLocales:
             (and on? (tell NSArray arrayWithObject: NSAllRomanInputSourcesLocaleIdentifier))))))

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
   #:popups (popup-surfaces popup-room popup-open! popup-place! (lambda (p) (values (popup-x p) (popup-y p)))
                            popup-present! popup-close!)
   ;; the dot in the close box, and the file's icon beside the title
   #:window-set-edited! (lambda (w on?) (with-autorelease (tellv (window-ns-window w) setDocumentEdited: #:type _BOOL on?)))
   #:window-set-file! (lambda (w path)
                        (with-autorelease
                          (tellv (window-ns-window w) setRepresentedURL: (and path (tell NSURL fileURLWithPath: #:type _NSString path)))))
   #:window-resize! resize! #:window-set-secure-input! set-secure-input!
   #:services (list cocoa-clipboard cocoa-global-keys cocoa-notifications cocoa-tray cocoa-app-progress
                    (make-cocoa-backdrops place-of-backdrop)
                    (cocoa-print-service queue-event! (lambda (w) (and (not (window-closed? w)) (window-ns-window w)))))
   #:capabilities (make-host-capabilities #:os 'macos)))
