#lang racket/base
;; Progress on the Dock icon (layer 3; rally #361): the tile shows a view, of the program's icon with a bar on it. A tile does not
;; animate, so work with no end in sight is a badge.
;;
;;   cocoa-app-progress    the service the backend lists (tree/app-progress.rkt). With RALLY_NO_ACTIVATE there is no Dock icon
(require ffi/unsafe "ffi.rkt" "app.rkt" "../../tree/app-progress.rkt")
(provide cocoa-app-progress)

(import-class NSImageView NSProgressIndicator)
(define NSProgressIndicatorStyleBar 0)

(define view #f)
(define bar #f)
(define (ensure-view! tile)
  (unless view
    (define size (tell #:type _NSSize tile size))
    (define-values (w h) (values (NSSize-width size) (NSSize-height size)))
    (set! view (tell (tell NSImageView alloc) initWithFrame: #:type _NSRect (make-NSRect (make-NSPoint 0.0 0.0) size)))
    (set! bar (tell (tell NSProgressIndicator alloc) initWithFrame: #:type _NSRect
                    (make-NSRect (make-NSPoint (* 0.08 w) (* 0.06 h)) (make-NSSize (* 0.84 w) (* 0.16 h)))))
    (tellv bar setStyle: #:type _NSUInteger NSProgressIndicatorStyleBar)
    (tellv bar setIndeterminate: #:type _BOOL #f)
    (tellv bar setMinValue: #:type _double 0.0)
    (tellv bar setMaxValue: #:type _double 1.0)
    (tellv view addSubview: bar)))

(define (show! value)
  (with-autorelease
    (define tile (tell app dockTile))
    (when (real? value)
      (ensure-view! tile)
      (tellv view setImage: (tell app applicationIconImage))
      (tellv bar setDoubleValue: #:type _double (real->double-flonum value)))
    (tellv tile setContentView: (and (real? value) view))
    (tellv tile setBadgeLabel: #:type _NSString (and (eq? value 'busy) "\u2026"))
    (tellv tile display)))

(define cocoa-app-progress (make-app-progress show! (lambda () (not no-activate?))))
