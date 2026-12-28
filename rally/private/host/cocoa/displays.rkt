#lang racket/base
;; The displays, and where a window is on them (layer 3, macOS only): its frame, zoomed or not, full screen, and the front. AppKit's y goes up
;; from the main display's bottom left; the desktop's here goes down from its top left.
(require ffi/unsafe "ffi.rkt" "app.rkt" "../native/backend.rkt" "../../base/geom.rkt" "../native/placement.rkt" "window-state.rkt")
(provide NSResizableWindowMask resize! to-front! place! note-normal-frame! window-place ns-screens screens set-fullscreen!)

(import-class NSScreen)

(define NSResizableWindowMask 8);; Its frame's corner stays, unless the window would leave the display's work area.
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
