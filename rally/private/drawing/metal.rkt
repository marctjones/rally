#lang racket/base
;; Textures on the Mac's GPU, for a drawing backend that makes frames on them and the Cocoa host, which shows them (layer 0,
;; macOS only; rally #374). Both use the one device and the one command queue here: Metal does the work of one queue in the
;; order it was given, so what a backend has drawn is there when the host copies it.
;;
;;   (metal)                    the device and the queue, as a pair of pointers, or #f when there is no GPU to use or it was
;;                              lost. Nothing of Metal is opened before the first call
;;   (lose-metal!)              from now on there is none: what draws goes on in memory
;;   (make-texture w h)         a texture of w x h pixels to draw on, premultiplied BGRA, or #f. What it holds at first is not
;;                              said. It goes when nothing holds the pointer, and its memory counts as Racket's until then
;;   (surface-texture s w h)    a texture that is an IOSurface's own memory, or #f; (release-texture! t) lets go of it
;;   (copy-texture! from to rects)   copies rectangles of pixels, #(left top right bottom), all inside both, and does not wait
;;                              for the GPU: only until the work is scheduled. From then on the system itself holds back whoever
;;                              reads a surface that is written to, the window server and IOSurfaceLock alike (rally #432).
;;                              -> #f when it could not, or when the GPU failed at an earlier copy, which is known only then
;;
;; Only what runs on macOS may require this: ffi/unsafe/objc needs its library.
(require racket/contract/base (rename-in ffi/unsafe [-> f:->]) ffi/unsafe/atomic "../../platform/private/system-objc.rkt")
(provide
 crumb
 (contract-out
  [metal (-> (or/c #f (cons/c cpointer? cpointer?)))]
  [lose-metal! (-> void?)]
  [make-texture (-> exact-positive-integer? exact-positive-integer? (or/c #f cpointer?))]
  [surface-texture (-> cpointer? exact-positive-integer? exact-positive-integer? (or/c #f cpointer?))]
  [release-texture! (-> cpointer? void?)]
  [copy-texture! (-> cpointer? cpointer? (listof (vector/c exact-nonnegative-integer? exact-nonnegative-integer? exact-nonnegative-integer? exact-nonnegative-integer?))
                     boolean?)]))

;; TEMPORARY
(define c-write (get-ffi-obj "write" #f (_fun _int _bytes _size f:-> _long)))
(define (crumb fmt . args) (define b (string->bytes/utf-8 (string-append "CRUMB " (apply format fmt args) "\n"))) (c-write 2 b (bytes-length b)))
(define metal-lib (ffi-lib "/System/Library/Frameworks/Metal.framework/Metal" #:fail (lambda () #f)))
(define create-device (and metal-lib (get-ffi-obj "MTLCreateSystemDefaultDevice" metal-lib (_fun f:-> _id) (lambda () #f))))
(import-class MTLTextureDescriptor NSInvocation)   ; once the framework is there

;; Atomic, since pools are a stack of the OS thread's and another thread of Racket's may open one. The body must not block for long.
(define push-pool (get-ffi-obj "objc_autoreleasePoolPush" #f (_fun f:-> _pointer)))
(define pop-pool (get-ffi-obj "objc_autoreleasePoolPop" #f (_fun _pointer f:-> _void)))
(define-syntax-rule (with-pool body ...) (call-with-pool (lambda () body ...)))
(define (call-with-pool body)
  (define pool #f)
  (dynamic-wind (lambda () (start-atomic) (set! pool (push-pool))) body (lambda () (pop-pool pool) (end-atomic))))

;; ---- the device --------------------------------------------------------------------------------------

(define opened 'not-yet)   ; then (cons device queue), held for good, or #f
(define (metal)
  (when (eq? opened 'not-yet)
    (set! opened
          (with-pool
            (define device (and create-device (create-device)))
            (define queue (and device (tell device newCommandQueue)))
            (and queue (cons device queue)))))
  opened)
(define (lose-metal!) (set! opened #f))

;; ---- textures ----------------------------------------------------------------------------------------

(define _NSUInteger _ulong)
(define _NSInteger _long)
(define BGRA8Unorm 80)
(define for-reading 1) (define for-drawing 4)     ; MTLTextureUsage
(define private-storage 2)                        ; MTLStorageMode: the GPU's alone
(define status-error 5)                           ; MTLCommandBufferStatus
(define largest 16384)                            ; pixels a side, on every Mac's GPU; Metal stops the process over more

;; make: descriptor -> texture. A texture's memory is not cleared, and it is the caller's to release.
(define (texture w h usage make)
  (and (metal) (<= w largest) (<= h largest)
       (with-pool
         (define d (tell MTLTextureDescriptor texture2DDescriptorWithPixelFormat: #:type _NSUInteger BGRA8Unorm
                         width: #:type _NSUInteger w height: #:type _NSUInteger h mipmapped: #:type _BOOL #f))
         (tellv d setUsage: #:type _NSUInteger usage)
         (make (car (metal)) d))))
(define (release-texture! t) (tellv (cast t _pointer _id) release))

(define (make-texture w h)
  (define t (texture w h (bitwise-ior for-reading for-drawing)
                     (lambda (device d)
                       (tellv d setStorageMode: #:type _NSUInteger private-storage)
                       (tell device newTextureWithDescriptor: d))))
  (when t
    ;; the collector sees a pointer and not the pixels behind it: a window that is resized makes a texture for each size
    (define weight (make-phantom-bytes (* 4 w h)))
    (register-finalizer t (lambda (t) (crumb "texture goes") (void/reference-sink weight) (release-texture! t) (crumb "gone"))))
  t)
(define (surface-texture surface w h)
  (texture w h for-reading
           (lambda (device d) (tell device newTextureWithDescriptor: d iosurface: #:type _pointer surface plane: #:type _NSUInteger 0))))

;; The copy goes through an NSInvocation, which takes each argument at a pointer: Racket CS 9.3 cannot compile a call that
;; passes a struct by value once the registers are used up ("np-expand-hand-coded: unexpected Triv").
(define copy-selector
  (selector copyFromTexture:sourceSlice:sourceLevel:sourceOrigin:sourceSize:toTexture:destinationSlice:destinationLevel:destinationOrigin:))
;; The last copy given to the GPU, retained: whether that failed is asked at the next.
(define last-copy #f)
(define (failed? work) (= status-error (tell #:type _NSUInteger work status)))
(define (copy-texture! from to rects)
  (and (metal)
       (with-pool
         (crumb "copy")
         (define work (tell (cdr (metal)) commandBuffer))
         (define encoder (and work (tell work blitCommandEncoder)))
         (and encoder
              (let* ([signature (tell encoder methodSignatureForSelector: #:type _SEL copy-selector)]
                     [copy (tell NSInvocation invocationWithMethodSignature: signature)]
                     [value (malloc 3 _NSUInteger 'atomic-interior)])   ; an MTLOrigin or MTLSize is three of them
                ;; the arguments count from 2, after the receiver and the selector; the invocation copies each value
                (define (argument! i) (tellv copy setArgument: #:type _pointer value atIndex: #:type _NSInteger (+ i 2)))
                (define (texture! i t) (ptr-set! value _pointer t) (argument! i))
                (define (numbers! i . ns)
                  (for ([n (in-list ns)] [k (in-naturals)]) (ptr-set! value _NSUInteger k n))
                  (argument! i))
                (tellv copy setSelector: #:type _SEL copy-selector)
                (texture! 0 from) (numbers! 1 0) (numbers! 2 0)      ; slice and level
                (texture! 5 to) (numbers! 6 0) (numbers! 7 0)
                (for ([r (in-list rects)])
                  (define-values (l t w h) (values (vector-ref r 0) (vector-ref r 1) (- (vector-ref r 2) (vector-ref r 0)) (- (vector-ref r 3) (vector-ref r 1))))
                  (when (and (> w 0) (> h 0))
                    (numbers! 3 l t 0) (numbers! 4 w h 1) (numbers! 8 l t 0)
                    (tellv copy invokeWithTarget: encoder)))
                (crumb "end")
                (tellv encoder endEncoding)
                (crumb "commit")
                (tellv work commit)
                (crumb "wait")
                (tellv work waitUntilScheduled)
                (crumb "scheduled")
                (define earlier last-copy)
                (set! last-copy (tell work retain))
                (begin0 (not (or (failed? work) (and earlier (failed? earlier))))
                        (when earlier (tellv earlier release)) (crumb "copied")))))))
