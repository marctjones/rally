#lang racket/base
;; Showing a frame (drawing/drawing-backend.rkt) in a Cocoa view (layer 3, macOS only). The view is layer-backed; its
;; layer's contents are an IOSurface that Core Animation composites without a copy. Two surfaces
;; alternate, so the one being written is never the one on screen, and only the damage rectangles are copied to it: from a
;; frame of pixels their rows, by the processor, and from a texture by the GPU (drawing/metal.rkt), which writes the surface's
;; own memory, so that nothing is read back (rally #374). Each surface remembers what it has not received yet (the other
;; one's updates). A CAMetalLayer instead would hand out its own textures, up to a second late, and need care of its own
;; to stay in step with a window being resized. A new CGImage per frame instead costs Core
;; Animation a full copy at commit (about 5 ms for a 1600x1200-pixel window, measured on the
;; racket-gui skia branch this comes from), so CGImage is only the fallback when IOSurface is missing.
;;
;;   (make-presenter view) -> presenter
;;   (present-frame! p frame damage)   damage: geom.rkt rects in points, or #f for all of it. -> #f, with the view as it was,
;;                                 when the frame is a texture and the GPU did not copy it, or not the one before it
;;   presentable-kinds             the kinds of frame it shows besides pixels
;;   (presented-argb p x y)        (list a r g b) at device pixel x, y of what the layer shows (tests)
;;   (presenter-path p)            'iosurface or 'cgimage
;;   (picture->ns-image picture)   a retained NSImage of it, at its scale
;;   (rest-presenter! p)           nobody sees the view: keeps only the surface that its layer shows, for the moment in which it is seen again
;;   (release-presenter! p)        lets its surfaces go; what the layer shows stays with the layer
;;   (refresh-layer! p)            set the layer's contents again (AppKit's updateLayer)
(require ffi/unsafe "ffi.rkt" "../../base/geom.rkt" "../../drawing/picture.rkt" (submod "../../drawing/picture.rkt" stored) "../../drawing/drawing-backend.rkt" "../../drawing/metal.rkt")
(provide presentable-kinds make-presenter present-frame! presented-argb presenter-path refresh-layer! picture->ns-image rest-presenter! release-presenter!)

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

(define presentable-kinds (if use-iosurface? '(metal) '()))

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

;; One of a view's two: an IOSurface or #f; a texture that is its memory, once a frame on the GPU was shown on it; and what it
;; has not received, as rectangles of pixels.
(struct buffer (surface [texture #:mutable] [owed #:mutable]))
(define (at s) (and s (cast s _pointer _intptr)))
(define count-of (io "CFGetRetainCount" (_fun _pointer -> _long)))
(define id-of (io "IOSurfaceGetID" (_fun _pointer -> _uint32)))
(define used? (io "IOSurfaceIsInUse" (_fun _pointer -> _bool)))
(define (about s) (and s (list (at s) 'id (id-of s) 'count (and count-of (count-of s)) 'base (at (IOSurfaceGetBaseAddress s)) 'used (used? s))))
(define (make-buffer pw ph) (let ([s (make-iosurface pw ph)]) (note! 'make pw ph (about s)) (buffer s #f (list (vector 0 0 pw ph)))))
(define (free-buffer! b)
  (note! 'free (about (buffer-surface b)))
  (when (buffer-texture b) (release-texture! (buffer-texture b)))
  (when (buffer-surface b) (CFRelease (buffer-surface b))))
;; Copies rectangles of a frame to it. -> whether it could
(define (write-buffer! b f rects)
  (define pw (frame-wide f)) (define ph (frame-high f)) (define surface (buffer-surface b))
  (cond
    [(not surface) #f]
    [(frame-stride f) (copy-rects! surface (frame-pointer f) (frame-stride f) pw ph rects)]
    [else
     (unless (buffer-texture b) (set-buffer-texture! b (surface-texture surface pw ph)))
     (and (buffer-texture b) (copy-texture! (frame-pointer f) (buffer-texture b) (within rects pw ph)))]))
(define (within rects pw ph)
  (for*/list ([r (in-list rects)]
              [l (in-value (max 0 (vector-ref r 0)))] [t (in-value (max 0 (vector-ref r 1)))]
              [rr (in-value (min pw (vector-ref r 2)))] [b (in-value (min ph (vector-ref r 3)))]
              #:when (and (< l rr) (< t b)))
    (vector l t rr b)))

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
(define (picture->ns-image p)
  (define img (cgimage (picture-stored p) (* 4 (picture-wide p)) (picture-wide p) (picture-high p)))
  (define-values (w h) (picture-size p))
  (begin0 (tell (tell NSImage alloc) initWithCGImage: #:type _pointer img
                size: #:type _NSSize (make-NSSize (exact->inexact w) (exact->inexact h)))
          (CGImageRelease img)))

(define (cgimage-argb img pw ph x y)
  (define buf (malloc 4 'atomic-interior))      ; Core Graphics keeps its address
  (memset buf 0 4)
  (define ctx (CGBitmapContextCreate buf 1 1 8 4 color-space
                                     (bitwise-ior kCGBitmapByteOrder32Big kCGImageAlphaPremultipliedFirst)))
  ;; Core Graphics' origin is the bottom left: place the image so pixel (x, y) is at (0, 0)
  (CGContextDrawImage ctx (make-NSRect (make-NSPoint (- x) (- (- ph y 1))) (make-NSSize pw ph)) img)
  (CGContextRelease ctx)
  (for/list ([i 4]) (ptr-ref buf _uint8 i)))

;; ---- the presenter ----------------------------------------------------------------------------------

;; bufs: #f or a vector of two buffers, of which the one that is not on screen may be #f until the next frame; front: the index on screen;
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

(define (present-frame! p f damage)
  (note! 'present (presenter-front p) (frame-wide f) (frame-high f) (frame-kind f) damage)
  (define s (frame-scale f))
  (define pw (frame-wide f)) (define ph (frame-high f))
  (define dev
    (if damage
        (for/list ([r (in-list damage)])
          (vector (exact-floor (* s (rect-x r))) (exact-floor (* s (rect-y r)))
                  (exact-ceiling (* s (rect-right r))) (exact-ceiling (* s (rect-bottom r)))))
        (list (vector 0 0 pw ph))))
  (define (present-image!)
    (define img (cgimage (frame-pointer f) (frame-stride f) pw ph))
    (define old (presenter-image p))
    (set-contents! p img s)
    (set-presenter-image! p img)
    (when old (CGImageRelease old)))
  (cond
    [use-iosurface?
     (unless (and (presenter-bufs p) (= pw (presenter-pw p)) (= ph (presenter-ph p)))
       (free-buffers! p)
       (set-presenter-bufs! p (vector (make-buffer pw ph) (make-buffer pw ph)))
       (set-presenter-pw! p pw) (set-presenter-ph! p ph))
     (define back-i (- 1 (presenter-front p)))
     (unless (vector-ref (presenter-bufs p) back-i) (vector-set! (presenter-bufs p) back-i (make-buffer pw ph)))
     (define back (vector-ref (presenter-bufs p) back-i))
     (define front (vector-ref (presenter-bufs p) (presenter-front p)))
     ;; the back surface also lacks what went to the front one since it was last written
     (define missing (merge (buffer-owed back) dev))
     (set-buffer-owed! front (merge (buffer-owed front) dev))
     (cond
       [(write-buffer! back f missing)
        (set-buffer-owed! back '())
        (set-presenter-front! p back-i)
        (set-contents! p (buffer-surface back) s)
        (note! 'shown (about (buffer-surface back)))
        (when (presenter-image p) (CGImageRelease (presenter-image p)) (set-presenter-image! p #f))
        #t]
       [(not (frame-stride f))   ; the driver paints it again, in memory, and presents that
        (set-buffer-owed! back missing)
        (lose-metal!)
        #f]
       [else   ; no surface, or it would not lock: this frame as an image, and the surface still owes it
        (log-warning "rally/host/cocoa: no writable IOSurface of ~ax~a pixels; presenting an image" pw ph)
        (set-buffer-owed! back missing)
        (present-image!)
        #t])]
    [else
     (set-presenter-pw! p pw) (set-presenter-ph! p ph)
     (present-image!)
     #t]))
(define (free-buffers! p)
  (when (presenter-bufs p) (for ([b (in-vector (presenter-bufs p))] #:when b) (free-buffer! b)))
  (set-presenter-bufs! p #f))
(define (rest-presenter! p)
  (note! 'rest (presenter-front p))
  (define bufs (presenter-bufs p))
  (define back-i (- 1 (presenter-front p)))
  (when (and bufs (vector-ref bufs back-i))
    (free-buffer! (vector-ref bufs back-i))
    (vector-set! bufs back-i #f)))

(define (release-presenter! p)
  (free-buffers! p)
  (when (presenter-image p) (CGImageRelease (presenter-image p)))
  (set-presenter-image! p #f) (set-presenter-contents! p #f))

(define (presenter-path p) (if use-iosurface? 'iosurface 'cgimage))

(define (refresh-layer! p)
  (when (presenter-contents p) (set-contents! p (presenter-contents p) (presenter-scale p))))

(define (presented-argb p x y)
  (define c (presenter-contents p))
  (cond
    [(not c) #f]
    [(not (presenter-image p))
     (define before (about c))
     (define answer (IOSurfaceLock c 1 #f)) ; read-only
     (define base (IOSurfaceGetBaseAddress c))
     (note! 'read x y 'lock answer 'before before 'locked (about c))
     (define off (+ (* y (IOSurfaceGetBytesPerRow c)) (* 4 x)))
     (define bgra (for/list ([i 4]) (ptr-ref base _uint8 (+ off i))))
     (IOSurfaceUnlock c 1 #f)
     (list (list-ref bgra 3) (list-ref bgra 2) (list-ref bgra 1) (list-ref bgra 0))]
    [else (cgimage-argb c (presenter-pw p) (presenter-ph p) x y)]))

(define (exact-floor v) (inexact->exact (floor v)))
(define (exact-ceiling v) (inexact->exact (ceiling v)))
