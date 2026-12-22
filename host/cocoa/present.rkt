#lang racket/base
;; Showing a frame bitmap in a Cocoa view (layer 3, macOS only). The view is layer-backed; its
;; layer's contents are an IOSurface that Core Animation composites without a copy. Two surfaces
;; alternate, so the one being written is never the one on screen, and only the rows of the damage
;; rectangles are copied from the frame bitmap's Cairo image surface; each surface remembers what
;; it has not received yet (the other one's updates). A new CGImage per frame instead costs Core
;; Animation a full copy at commit (about 5 ms for a 1600x1200-pixel window, measured on the
;; racket-gui skia branch this comes from), so CGImage is only the fallback when IOSurface is missing.
;;
;;   (make-presenter view) -> presenter
;;   (present-bitmap! p bitmap damage)   damage: geom.rkt rects in points, or #f for all of it
;;   (presented-argb p x y)        (list a r g b) at device pixel x, y of what the layer shows (tests)
;;   (presenter-path p)            'iosurface or 'cgimage
;;   (release-presenter! p)        lets its surfaces go; what the layer shows stays with the layer
;;   (bitmap->ns-image bitmap)     a retained NSImage of it, at its scale
;;   (refresh-layer! p)            set the layer's contents again (AppKit's updateLayer)
(require ffi/unsafe racket/class racket/draw racket/draw/unsafe/cairo-lib "ffi.rkt" "../../geom.rkt")
(provide make-presenter present-bitmap! presented-argb presenter-path refresh-layer! release-presenter! bitmap->ns-image)

(define cairo_surface_flush (get-ffi-obj "cairo_surface_flush" cairo-lib (_fun _pointer -> _void)))
(define cairo_image_surface_get_data (get-ffi-obj "cairo_image_surface_get_data" cairo-lib (_fun _pointer -> _pointer)))
(define cairo_image_surface_get_stride (get-ffi-obj "cairo_image_surface_get_stride" cairo-lib (_fun _pointer -> _int)))

;; ---- IOSurface ------------------------------------------------------------------------------------

(define iosurface-lib
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (ffi-lib "/System/Library/Frameworks/IOSurface.framework/IOSurface")))
(define (io name type) (and iosurface-lib (get-ffi-obj name iosurface-lib type (lambda () #f))))
(define IOSurfaceCreate (io "IOSurfaceCreate" (_fun _pointer -> _pointer)))
(define IOSurfaceLock (io "IOSurfaceLock" (_fun _pointer _uint32 _pointer -> _int)))
(define IOSurfaceUnlock (io "IOSurfaceUnlock" (_fun _pointer _uint32 _pointer -> _int)))
(define IOSurfaceGetBaseAddress (io "IOSurfaceGetBaseAddress" (_fun _pointer -> _pointer)))
(define IOSurfaceGetHeight (io "IOSurfaceGetHeight" (_fun _pointer -> _size)))
(define IOSurfaceGetBytesPerRow (io "IOSurfaceGetBytesPerRow" (_fun _pointer -> _size)))
(define-cf CFRelease (_fun _pointer -> _void))
(import-class NSNumber NSDictionary NSArray)

;; RALLY_PRESENT=cgimage selects the fallback (to compare the two)
(define use-iosurface? (and IOSurfaceCreate (not (equal? (getenv "RALLY_PRESENT") "cgimage"))))

(define (make-iosurface pw ph)
  (define (key n) (get-ffi-obj n iosurface-lib _pointer))
  (define (num n) (tell NSNumber numberWithLong: #:type _long n))
  (with-autorelease
    (IOSurfaceCreate
     (tell NSDictionary
           dictionaryWithObjects: (tell NSArray arrayWithObjects: #:type (_list i _id)
                                        (list (num pw) (num ph) (num 4) (num #x42475241)) ; 'BGRA', premultiplied as Cairo's ARGB32
                                        count: #:type _NSUInteger 4)
           forKeys: (tell NSArray arrayWithObjects: #:type (_list i _pointer)
                          (map key '("kIOSurfaceWidth" "kIOSurfaceHeight" "kIOSurfaceBytesPerElement" "kIOSurfacePixelFormat"))
                          count: #:type _NSUInteger 4)))))

;; rects: device-pixel #(l t r b); copies those rows of src into surf, within what both really hold
;; (their own strides and heights, not only the size asked for). #f, and nothing written, when the
;; surface cannot be locked.
(define (copy-rects! surf src src-stride pw ph rects)
  (cond
    [(not (zero? (IOSurfaceLock surf 0 #f))) #f]
    [else
     (define dst (IOSurfaceGetBaseAddress surf))
     (define dst-stride (IOSurfaceGetBytesPerRow surf))
     (define w (min pw (quotient dst-stride 4) (quotient src-stride 4)))
     (define h (min ph (IOSurfaceGetHeight surf)))
     (when dst
       (for ([r (in-list rects)])
         (define l (max 0 (vector-ref r 0))) (define t (max 0 (vector-ref r 1)))
         (define rr (min w (vector-ref r 2))) (define b (min h (vector-ref r 3)))
         (when (and (< l rr) (< t b))
           (define n (* 4 (- rr l)))
           (for ([y (in-range t b)])
             (memcpy dst (+ (* y dst-stride) (* 4 l)) src (+ (* y src-stride) (* 4 l)) n)))))
     (IOSurfaceUnlock surf 0 #f)
     (and dst #t)]))

(define (union a b)
  (vector (min (vector-ref a 0) (vector-ref b 0)) (min (vector-ref a 1) (vector-ref b 1))
          (max (vector-ref a 2) (vector-ref b 2)) (max (vector-ref a 3) (vector-ref b 3))))
(define (touch? a b)
  (and (<= (vector-ref a 0) (vector-ref b 2)) (<= (vector-ref b 0) (vector-ref a 2))
       (<= (vector-ref a 1) (vector-ref b 3)) (<= (vector-ref b 1) (vector-ref a 3))))
;; rs added to into: touching rectangles merge; beyond 8, their bounding box
(define (merge into rs)
  (define l
    (for/fold ([l into]) ([r (in-list rs)])
      (let loop ([r r] [l l] [kept '()])
        (cond [(null? l) (cons r kept)]
              [(touch? r (car l)) (loop (union r (car l)) (append kept (cdr l)) '())]
              [else (loop r (cdr l) (cons (car l) kept))]))))
  (if (> (length l) 8) (list (for/fold ([u (car l)]) ([r (in-list (cdr l))]) (union u r))) l))

;; ---- CGImage, the fallback ----------------------------------------------------------------------

(define-cg CGColorSpaceCreateDeviceRGB (_fun -> _pointer))
(define-cf CFDataCreate (_fun _pointer _pointer _long -> _pointer))
(define-cg CGDataProviderCreateWithCFData (_fun _pointer -> _pointer))
(define-cg CGDataProviderRelease (_fun _pointer -> _void))
(define-cg CGImageCreate (_fun _size _size _size _size _size _pointer _uint32 _pointer _pointer _bool _int -> _pointer))
(define-cg CGImageRelease (_fun _pointer -> _void))
(define-cg CGBitmapContextCreate (_fun _pointer _size _size _size _size _pointer _uint32 -> _pointer))
(define-cg CGContextDrawImage (_fun _pointer _NSRect _pointer -> _void))
(define-cg CGContextRelease (_fun _pointer -> _void))
(define kCGImageAlphaPremultipliedFirst 2)
(define kCGBitmapByteOrder32Little (arithmetic-shift 2 12))
(define kCGBitmapByteOrder32Big (arithmetic-shift 4 12))
(define color-space (CGColorSpaceCreateDeviceRGB))

(define (cgimage src stride pw ph)
  (define data (CFDataCreate #f src (* stride ph)))
  (define prov (CGDataProviderCreateWithCFData data))
  (begin0 (CGImageCreate pw ph 8 32 stride color-space
                         (bitwise-ior kCGBitmapByteOrder32Little kCGImageAlphaPremultipliedFirst) prov #f #f 0)
          (CGDataProviderRelease prov)
          (CFRelease data)))

(import-class NSImage)
(define (bitmap->ns-image bm)
  (define cs (send bm get-handle))
  (cairo_surface_flush cs)
  (define (pixels v) (exact-ceiling (* v (send bm get-backing-scale))))
  (define img (cgimage (cairo_image_surface_get_data cs) (cairo_image_surface_get_stride cs)
                       (pixels (send bm get-width)) (pixels (send bm get-height))))
  (begin0 (tell (tell NSImage alloc) initWithCGImage: #:type _pointer img
                size: #:type _NSSize (make-NSSize (exact->inexact (send bm get-width)) (exact->inexact (send bm get-height))))
          (CGImageRelease img)))

(define (cgimage-argb img pw ph x y)
  (define buf (make-bytes 4 0))
  (define ctx (CGBitmapContextCreate buf 1 1 8 4 color-space
                                     (bitwise-ior kCGBitmapByteOrder32Big kCGImageAlphaPremultipliedFirst)))
  ;; Core Graphics' origin is the bottom left: place the image so pixel (x, y) is at (0, 0)
  (CGContextDrawImage ctx (make-NSRect (make-NSPoint (- x) (- (- ph y 1))) (make-NSSize pw ph)) img)
  (CGContextRelease ctx)
  (bytes->list buf))

;; ---- the presenter ----------------------------------------------------------------------------------

;; bufs: #f or a vector of two (mcons surface pending-rects); front: the index on screen;
;; contents: what the layer shows (an IOSurface or a CGImage); image: a CGImage to release
(struct presenter (view [bufs #:mutable] [pw #:mutable] [ph #:mutable] [front #:mutable]
                        [contents #:mutable] [image #:mutable] [scale #:mutable]))

(define (make-presenter view) (presenter view #f 0 0 0 #f #f 1))

(define (set-contents! p contents scale)
  (with-autorelease
    (define layer (tell (presenter-view p) layer))
    (when layer
      (tellv layer setContentsScale: #:type _CGFloat (exact->inexact scale))
      (tellv layer setContents: #:type _pointer contents)))
  (set-presenter-contents! p contents)
  (set-presenter-scale! p scale))

(define (present-bitmap! p bm damage)
  (define s (send bm get-backing-scale))
  (define pw (inexact->exact (ceiling (* s (send bm get-width)))))
  (define ph (inexact->exact (ceiling (* s (send bm get-height)))))
  (define cs (send bm get-handle))
  (cairo_surface_flush cs)
  (define src (cairo_image_surface_get_data cs))
  (define stride (cairo_image_surface_get_stride cs))
  (define all (vector 0 0 pw ph))
  (define dev
    (if damage
        (for/list ([r (in-list damage)])
          (vector (exact-floor (* s (rect-x r))) (exact-floor (* s (rect-y r)))
                  (exact-ceiling (* s (rect-right r))) (exact-ceiling (* s (rect-bottom r)))))
        (list all)))
  (define (present-image!)
    (define img (cgimage src stride pw ph))
    (define old (presenter-image p))
    (set-contents! p img s)
    (set-presenter-image! p img)
    (when old (CGImageRelease old)))
  (cond
    [use-iosurface?
     (unless (and (presenter-bufs p) (= pw (presenter-pw p)) (= ph (presenter-ph p)))
       (when (presenter-bufs p) (for ([b (in-vector (presenter-bufs p))] #:when (mcar b)) (CFRelease (mcar b))))
       (set-presenter-bufs! p (vector (mcons (make-iosurface pw ph) (list all)) (mcons (make-iosurface pw ph) (list all))))
       (set-presenter-pw! p pw) (set-presenter-ph! p ph))
     (define back-i (- 1 (presenter-front p)))
     (define back (vector-ref (presenter-bufs p) back-i))
     (define front (vector-ref (presenter-bufs p) (presenter-front p)))
     ;; the back surface also lacks what went to the front one since it was last written
     (define missing (merge (mcdr back) dev))
     (set-mcdr! front (merge (mcdr front) dev))
     (cond
       [(and (mcar back) (copy-rects! (mcar back) src stride pw ph missing))
        (set-mcdr! back '())
        (set-presenter-front! p back-i)
        (set-contents! p (mcar back) s)
        (when (presenter-image p) (CGImageRelease (presenter-image p)) (set-presenter-image! p #f))]
       [else   ; no surface, or it would not lock: this frame as an image, and the surface still owes it
        (log-warning "rally/host/cocoa: no writable IOSurface of ~ax~a pixels; presenting an image" pw ph)
        (set-mcdr! back missing)
        (present-image!)])]
    [else
     (set-presenter-pw! p pw) (set-presenter-ph! p ph)
     (present-image!)]))

(define (release-presenter! p)
  (when (presenter-bufs p) (for ([b (in-vector (presenter-bufs p))] #:when (mcar b)) (CFRelease (mcar b))))
  (when (presenter-image p) (CGImageRelease (presenter-image p)))
  (set-presenter-bufs! p #f) (set-presenter-image! p #f) (set-presenter-contents! p #f))

(define (presenter-path p) (if use-iosurface? 'iosurface 'cgimage))

(define (refresh-layer! p)
  (when (presenter-contents p) (set-contents! p (presenter-contents p) (presenter-scale p))))

(define (presented-argb p x y)
  (define c (presenter-contents p))
  (cond
    [(not c) #f]
    [(not (presenter-image p))
     (IOSurfaceLock c 1 #f) ; read-only
     (define base (IOSurfaceGetBaseAddress c))
     (define off (+ (* y (IOSurfaceGetBytesPerRow c)) (* 4 x)))
     (define bgra (for/list ([i 4]) (ptr-ref base _uint8 (+ off i))))
     (IOSurfaceUnlock c 1 #f)
     (list (list-ref bgra 3) (list-ref bgra 2) (list-ref bgra 1) (list-ref bgra 0))]
    [else (cgimage-argb c (presenter-pw p) (presenter-ph p) x y)]))

(define (exact-floor v) (inexact->exact (floor v)))
(define (exact-ceiling v) (inexact->exact (ceiling v)))
