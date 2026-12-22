#lang racket/base
;; A bitmap as a window's icon on Windows (layer 3; rally #252): (bitmap->icon bm) -> an HICON, which the caller destroys
;; with DestroyIcon, or #f when Windows makes none.
(require (rename-in racket/contract/base [-> c:->]) racket/class racket/math (only-in racket/draw bitmap%) ffi/unsafe "ffi.rkt")
(provide (contract-out [bitmap->icon (c:-> (is-a?/c bitmap%) (or/c #f cpointer?))]
                       [argb->bgra (c:-> bytes? bytes?)]))

;; racket/draw's bytes, alpha first, in the order Windows keeps them; both with colours not multiplied by alpha
(define (argb->bgra b)
  (define out (make-bytes (bytes-length b)))
  (for ([i (in-range 0 (bytes-length b) 4)])
    (for ([j (in-range 4)]) (bytes-set! out (+ i j) (bytes-ref b (+ i (- 3 j))))))
  out)

(define (bitmap->icon bm)
  (define s (send bm get-backing-scale))
  (define-values (w h) (values (exact-ceiling (* s (send bm get-width))) (exact-ceiling (* s (send bm get-height)))))
  (define pixels (make-bytes (* 4 w h)))
  (send bm get-argb-pixels 0 0 w h pixels #:unscaled? #t)
  (define-values (color bits)
    (CreateDIBSection #f (make-BITMAPINFOHEADER (ctype-sizeof _BITMAPINFOHEADER) w (- h) 1 32 BI_RGB 0 0 0 0 0) DIB_RGB_COLORS #f 0))
  (cond
    [color
     (memcpy bits (argb->bgra pixels) (* 4 w h))
     (GdiFlush)
     ;; an icon needs a mask too; the alpha of its pixels is what counts
     (define mask (CreateBitmap w h 1 1 #f))
     (begin0 (CreateIconIndirect (make-ICONINFO 1 0 0 mask color))   ; which copies both
             (DeleteObject color)
             (when mask (DeleteObject mask)))]
    [else #f]))

(module+ test
  (require rackunit)
  (check-equal? (argb->bgra (bytes 1 2 3 4 5 6 7 8)) (bytes 4 3 2 1 8 7 6 5))
  (when windows?
    (define icon (bitmap->icon (make-object bitmap% 32 32 #f #t)))
    (check-true (cpointer? icon))
    (check-false (zero? (DestroyIcon icon)))))
