#lang racket/base
;; RallyView (layer 3, macOS only), the content of a window and of each of its popups: it shows the frame, turns AppKit's events into the
;; host's, is the input method's client and answers VoiceOver. The work of each method is in the module of its subject.
(require ffi/unsafe "ffi.rkt" "app.rkt" "../../base/geom.rkt" "drag.rkt" "present.rkt" "accessibility.rkt" "../native/frame-clock.rkt"
         "window-state.rkt" "pointer.rkt" "drops.rkt" "text-input.rkt")
(provide add-view!)

(import-class NSView NSArray NSTrackingArea)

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
