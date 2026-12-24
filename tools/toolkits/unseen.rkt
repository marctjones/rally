#lang racket/base
;; Has a racket/gui program show windows that nobody sees and take no focus, as RALLY_HIDDEN=1 does for Rally (macOS only).
;; Require this before racket/gui: what it registers is read as that is loaded. The Dock may show an icon for a moment.
(require ffi/unsafe ffi/unsafe/global ffi/unsafe/objc racket/class)
(provide unseen)
(void (register-process-global #"Racket-GUI-no-front" (ptr-add #f 1)))   ; mred/private/wx/cocoa/queue.rkt
(import-class NSApplication)

;; A mixin for frame%.
(define (unseen frame%)
  (class frame%
    (super-new)
    (define/override (show on?)
      (define window (send this get-handle))
      (tellv window setAlphaValue: #:type _double (/ 1.0 255.0))   ; not 0: that is a window which gets no frames
      (tellv window setHasShadow: #:type _BOOL #f)
      (tellv window setIgnoresMouseEvents: #:type _BOOL #t)
      (super show on?)
      (tellv (tell NSApplication sharedApplication) setActivationPolicy: #:type _long 1))))   ; an accessory: no Dock icon
