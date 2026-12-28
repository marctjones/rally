#lang racket/base
;; What the Mac says of looks (layer 3, macOS only), and its changes, which come as host-appearance.
(require ffi/unsafe "ffi.rkt" "app.rkt" "../native/backend.rkt" "../../drawing/system-look.rkt"
         (only-in "../../drawing/current-backend.rkt" current-drawing-backend)
         (only-in "../../drawing/drawing-backend.rkt" drawing-backend-features))
(provide appearance observe-appearance!)

(import-class NSWorkspace NSNotificationCenter NSColor NSColorSpace NSObject)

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
