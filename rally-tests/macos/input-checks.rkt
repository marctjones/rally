#lang racket/base
;; What was checked by hand before (rally #315): that macOS's own secure input goes on and off with a password field
;; (#222), and that a trackpad's scrolling, a narrow window's toolbar and the pointer in a grid's cell editor work through
;; the real window. rally-cocoa-host-test.rkt runs it. No event leaves this process, and with RALLY_HIDDEN=1 nothing shows.
(require rackunit racket/list ffi/unsafe ffi/unsafe/objc
         "../../rally/private/base/geom.rkt" "../../rally/private/mechanisms/layout.rkt" "../../rally/private/runtime/root.rkt" "../../rally/private/tree/action.rkt" "../../rally/private/tree/element-author.rkt"
         "../../rally/private/mechanisms/grid-source.rkt" "../../rally/private/elements/text.rkt" "../../rally/private/elements/text-field.rkt" "../../rally/private/elements/scroll-area.rkt"
         "../../rally/private/elements/grid-view.rkt" "../../rally/private/controls/toolbar.rkt" "../../rally/private/theme/default.rkt" "../../rally/private/windows/window.rkt"
         (only-in "../../rally/private/host/native/driver.rkt" native-window-handle) "../on-screen.rkt" "../missing.rkt" "support.rkt")
(unless (on-screen? "the Cocoa host's input checks") (exit 0))

(define _NSPoint (from "ffi.rkt" '_NSPoint)) (define make-NSPoint (from "ffi.rkt" 'make-NSPoint))
(define NSPoint-x (from "ffi.rkt" 'NSPoint-x)) (define NSPoint-y (from "ffi.rkt" 'NSPoint-y))
(define _NSRect (from "ffi.rkt" '_NSRect)) (define NSRect-size (from "ffi.rkt" 'NSRect-size))
(define NSSize-height (from "ffi.rkt" 'NSSize-height)) (define _NSSize (from "ffi.rkt" '_NSSize)) (define make-NSSize (from "ffi.rkt" 'make-NSSize))
(define (view-of w) ((from "backend.rkt" 'window-ns-view) (native-window-handle w)))
(define (nswin-of w) ((from "backend.rkt" 'window-ns-window) (native-window-handle w)))
;; A point of the window's content (y down) as AppKit's (y up)
(define (window-point w x y)
  (tell #:type _NSPoint (view-of w) convertPoint: #:type _NSPoint (make-NSPoint (exact->inexact x) (exact->inexact y)) toView: #f))

;; ---- passwords -----------------------------------------------------------------------------------------

(define carbon (ffi-lib "/System/Library/Frameworks/Carbon.framework/Carbon"))
(define system-secure? (get-ffi-obj "IsSecureEventInputEnabled" carbon (_fun -> _stdbool)))

;; These windows never have the keyboard, so AppKit's word that one has it, and that the application is the active one, is
;; given here in its place, to the same methods. The answer is the system's own.
(test-case "macOS's secure input is on only while a password field has the keyboard (#222)"
  (cond
    [(system-secure?) (skip "the check of a password field: another program has secure input on")]
    [else
     (define secret (text-field #:name "Password" #:obscured? #t))
     (define plain (text-field #:name "Name"))
     (define w (open-window (column secret plain) #:title "Rally password" #:width 240 #:height 120 #:theme light-theme))
     (define nswin (nswin-of w))
     (define app-delegate (tell (tell (objc_lookUpClass "NSApplication") sharedApplication) delegate))   ; there once a window is
     (check-not-false app-delegate)
     (define (active! on?) (if on? (tellv app-delegate applicationDidBecomeActive: #f) (tellv app-delegate applicationDidResignActive: #f)))
     (define (key! on?) (if on? (tellv nswin windowDidBecomeKey: #f) (tellv nswin windowDidResignKey: #f)))
     (define (focus! el) (root-focus! (window-root w) el) (settle))
     (dynamic-wind
      void
      (lambda ()
        (settle)
        (active! #t) (key! #t) (settle)
        (focus! plain)
        (check-false (system-secure?) "a plain field")
        (focus! secret)
        (check-true (system-secure?) "a password field")
        (focus! plain)
        (check-false (system-secure?) "the focus went to a plain field")
        (focus! secret)
        ;; at once, with no turn of the loop between
        (active! #f)
        (check-false (system-secure?) "another application is the active one")
        (active! #t)
        (check-true (system-secure?) "and back")
        (key! #f)
        (check-false (system-secure?) "another window has the keyboard")
        (key! #t) (settle)
        (check-true (system-secure?))
        (window-close! w) (settle)
        (check-false (system-secure?) "the window closed"))
      (lambda () (active! #f)))
     (check-false (system-secure?))]))

;; ---- scrolling -----------------------------------------------------------------------------------------

(define cg (ffi-lib "/System/Library/Frameworks/CoreGraphics.framework/CoreGraphics"))
;; units 0: points, which is what a trackpad sends; the three deltas are down, across and unused
(define scroll-event (get-ffi-obj "CGEventCreateScrollWheelEvent2" cg (_fun _pointer _uint32 _uint32 _int32 _int32 _int32 -> _pointer)))
(define set-location! (get-ffi-obj "CGEventSetLocation" cg (_fun _pointer _NSPoint -> _void)))
(define cf-release (get-ffi-obj "CFRelease" (ffi-lib "/System/Library/Frameworks/CoreFoundation.framework/CoreFoundation") (_fun _pointer -> _void)))
;; Fingers that move the content by dy points, over a point of w. The event has no window, so its place is on the screen, whose
;; y goes down from the first display's top for CoreGraphics and up from its bottom for AppKit.
(define (fingers! w x y dy)
  (define p (window-point w x y))
  (define screen (tell #:type _NSRect (tell (tell (objc_lookUpClass "NSScreen") screens) objectAtIndex: #:type _ulong 0) frame))
  (define e (scroll-event #f 0 1 dy 0 0))
  (set-location! e (make-NSPoint (NSPoint-x p) (- (NSSize-height (NSRect-size screen)) (NSPoint-y p))))
  (define ns (tell (objc_lookUpClass "NSEvent") eventWithCGEvent: #:type _pointer e))
  (check-true (tell #:type _BOOL ns hasPreciseScrollingDeltas) "a trackpad's event")
  (tellv (view-of w) scrollWheel: ns)
  (cf-release e))

(test-case "a trackpad's scrolling goes as far as the fingers, however slowly (#267, #268)"
  (define area (scroll-area (column (for/list ([i 100]) (text (format "Line ~a" i)))) #:grow 1))
  (define w (open-window (column area) #:title "Rally scrolling" #:width 240 #:height 200 #:theme light-theme))
  (settle)
  (for ([_ 40]) (fingers! w 100 100 -1))
  (step-until (lambda () (= (scroll-area-offset area) 40)) 2000)
  (check-= (scroll-area-offset area) 40 0 "a point at a time")
  (for ([_ 3]) (fingers! w 100 100 -120))
  (step-until (lambda () (= (scroll-area-offset area) 400)) 2000)
  (check-= (scroll-area-offset area) 400 0 "fast")
  (for ([_ 10]) (fingers! w 100 100 30))
  (step-until (lambda () (= (scroll-area-offset area) 100)) 2000)
  (check-= (scroll-area-offset area) 100 0 "and back")
  (window-close! w) (settle))

;; ---- a narrow window ---------------------------------------------------------------------------------

(test-case "a toolbar's buttons go behind More as the window gets narrow, and come back (#322)"
  (define tb (toolbar (for/list ([i 8]) (action (string->symbol (format "a~a" i)) (format "Action ~a" i) #:run void))))
  (define w (open-window (column tb) #:title "Rally toolbar" #:width 900 #:height 120 #:theme light-theme))
  (define (shown) (count element-visible? (element-children tb)))
  (define (width! n) (tellv (nswin-of w) setContentSize: #:type _NSSize (make-NSSize (exact->inexact n) 120.0)) (settle 10))
  (define (inside?) (for/and ([k (in-list (element-children tb))] #:when (element-visible? k))
                      (<= (rect-right (element-absolute-bounds k)) (root-width (window-root w)))))
  (settle)
  (define all (shown))
  (width! 300)
  (check-true (< 1 (shown) all) (format "~a of ~a" (shown) all))
  (check-true (inside?))
  (width! 900)
  (check-equal? (shown) all)
  (window-close! w) (settle))

;; ---- a grid's cell editor -----------------------------------------------------------------------------

(test-case "the pointer in a grid's cell editor places the caret and selects (#327)"
  (define cells (vector (vector "London" "Paris") (vector "Rome" "Oslo")))
  (define grid
    (grid-view #:source (grid-source #:rows (lambda () 2) #:columns (lambda () 2)
                                     #:cell (lambda (r c) (vector-ref (vector-ref cells r) c)))
               #:on-edit void #:grow 1))
  (define w (open-window (column grid) #:title "Rally grid" #:width 400 #:height 200 #:theme light-theme))
  (settle)
  (check-true (grid-view-select! grid '(cell 0 0)))
  (check-true (grid-view-begin-edit! grid))
  (settle)
  (define b (grid-view-cell-rect grid 0 0))
  (define y (+ (rect-y b) (/ (rect-h b) 2)))
  (define left (+ (rect-x b) 2)) (define right (- (rect-right b) 4))
  (define (mouse! type x) (let ([p (window-point w x y)]) (post-mouse! (nswin-of w) type (NSPoint-x p) (NSPoint-y p)) (settle 3)))
  (define (type! s)
    (tellv (view-of w) insertText: #:type (from "ffi.rkt" '_NSString) s
           replacementRange: #:type (from "ffi.rkt" '_NSRange) ((from "ffi.rkt" 'make-NSRange) (from "ffi.rkt" 'NSNotFound) 0))
    (settle))
  (mouse! 1 left) (mouse! 2 left)
  (type! ">")
  (check-equal? (grid-view-draft grid) ">London" "the caret went where the press was")
  (mouse! 1 left) (mouse! 6 right) (mouse! 2 right)
  (type! "X")
  (check-equal? (grid-view-draft grid) "X" "a drag selects")
  (window-close! w) (settle))
