#lang racket/base
;; A picture as a window's icon on Windows (layer 3; rally #252): (picture->icon p) -> an HICON, which the caller destroys
;; with DestroyIcon, or #f when Windows makes none.
(require (rename-in racket/contract/base [-> c:->]) (only-in "../../drawing/picture.rkt" picture? picture-pixels pixels->picture) ffi/unsafe "ffi.rkt")
(provide (contract-out [picture->icon (c:-> picture? (or/c #f cpointer?))]
                       [rgba->bgra (c:-> bytes? bytes?)]))

;; A picture's bytes in the order Windows keeps them; both with colours not multiplied by alpha
(define (rgba->bgra b)
  (define out (make-bytes (bytes-length b)))
  (for* ([i (in-range 0 (bytes-length b) 4)] [(from to) (in-parallel '(2 1 0 3) '(0 1 2 3))])
    (bytes-set! out (+ i to) (bytes-ref b (+ i from))))
  out)

(define (picture->icon p)
  (define-values (w h pixels) (picture-pixels p))
  (define-values (color bits)
    (CreateDIBSection #f (make-BITMAPINFOHEADER (ctype-sizeof _BITMAPINFOHEADER) w (- h) 1 32 BI_RGB 0 0 0 0 0) DIB_RGB_COLORS #f 0))
  (cond
    [color
     (memcpy bits (rgba->bgra pixels) (* 4 w h))
     (GdiFlush)
     ;; an icon needs a mask too; the alpha of its pixels is what counts
     (define mask (CreateBitmap w h 1 1 #f))
     (begin0 (CreateIconIndirect (make-ICONINFO 1 0 0 mask color))   ; which copies both
             (DeleteObject color)
             (when mask (DeleteObject mask)))]
    [else #f]))

(module+ test
  (require rackunit)
  (check-equal? (rgba->bgra (bytes 1 2 3 4 5 6 7 8)) (bytes 3 2 1 4 7 6 5 8))
  (when windows?
    (define icon (picture->icon (pixels->picture 32 32 (make-bytes (* 4 32 32) 255))))
    (check-true (cpointer? icon))
    (check-false (zero? (DestroyIcon icon)))))
