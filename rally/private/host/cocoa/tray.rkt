#lang racket/base
;; The tray icon on macOS (layer 3; rally #361): an NSStatusItem in the menu bar.
;;
;;   cocoa-tray    the service the backend lists (mechanisms/tray.rkt)
;;
;; An item with a menu opens it on any click. One with an action of its own has the menu only while the other button, or a click with
;; Control, opens it. With RALLY_NO_ACTIVATE (app.rkt) there is none: a test shows the person at the machine nothing.
(require ffi/unsafe "ffi.rkt" "app.rkt" "menu.rkt" "../../mechanisms/tray.rkt" "../../drawing/picture.rkt" (only-in "../../drawing/gfx.rkt" write-picture)
         (only-in "../native/backend.rkt" host-call))
(provide cocoa-tray)

(import-class NSObject NSStatusBar NSImage NSData)
(define NSVariableStatusItemLength -1.0)
(define NSEventTypeRightMouseUp 4)
(define NSEventMaskLeftMouseUp 4) (define NSEventMaskRightMouseUp 16)
(define control-bit (arithmetic-shift 1 18))
(define icon-height 18.0)

(define item #f)                 ; the NSStatusItem, while it shows
(define menu #f)                 ; its NSMenu, or #f for one with no entries
(define press! void)
(define (press-soon! what) (define press press!) (queue-event! (host-call (lambda () (press what)))))

(define (open-menu!)
  (when (and item menu)
    (tellv item setMenu: menu)
    (tellv (tell item button) performClick: #f)   ; returns when the menu has closed
    (when item (tellv item setMenu: #f))))
(define-callback-class RallyTrayTarget NSObject
  []
  [-a _void (rallyTrayClick: [_id sender])
      (guarded (void)
        (define e (tell app currentEvent))
        (if (and e (or (= NSEventTypeRightMouseUp (tell #:type _NSUInteger e type))
                       (not (zero? (bitwise-and control-bit (tell #:type _NSUInteger e modifierFlags))))))
            (open-menu!)
            (press-soon! 'click)))])
(define target (tell (tell RallyTrayTarget alloc) init))

;; An icon by name is the one menus show: a template, in the menu bar's own colour. A picture is as high as the bar has room for.
(define last-picture #f)         ; (cons picture NSImage)
(define (image-of icon)
  (cond
    [(symbol? icon) (icon-image icon)]
    [(and last-picture (eq? icon (car last-picture))) (cdr last-picture)]
    [else
     (define png (write-picture icon))
     (define-values (w h) (picture-size icon))
     (define image (tell (tell NSImage alloc) initWithData: (tell NSData dataWithBytes: #:type _bytes png length: #:type _NSUInteger (bytes-length png))))
     (tellv image setSize: #:type _NSSize (make-NSSize (* 1.0 icon-height (/ w h)) icon-height))
     (when last-picture (release (cdr last-picture)))
     (set! last-picture (cons icon image))
     image]))

(define (show! icon title items click? pressed!)
  (cond
    [(offered?)
     (with-autorelease
       (unless item
         (set! item (retain (tell (tell NSStatusBar systemStatusBar) statusItemWithLength: #:type _CGFloat NSVariableStatusItemLength))))
       (set! press! pressed!)
       (define button (tell item button))
       (tellv button setImage: (image-of icon))
       (tellv button setToolTip: #:type _NSString title)
       (tellv button setAccessibilityLabel: #:type _NSString title)
       (define filled (set-outside-menu! items press-soon!))
       (set! menu (and (pair? items) filled))
       (cond
         [click?
          (tellv item setMenu: #f)
          (tellv button setTarget: target)
          (tellv button setAction: #:type _SEL (selector rallyTrayClick:))
          (void (tell #:type _NSInteger button sendActionOn: #:type _NSUInteger (bitwise-ior NSEventMaskLeftMouseUp NSEventMaskRightMouseUp)))]
         [else (tellv item setMenu: menu)]))
     #t]
    [else #f]))
(define (hide!)
  (when item
    (define gone item)
    (set! item #f)
    (with-autorelease
      (tellv (tell NSStatusBar systemStatusBar) removeStatusItem: gone)
      (release gone))))
(define (offered?) (not no-activate?))

(define cocoa-tray (make-tray-service show! hide! offered?))
