#lang racket/base
;; What a window shows, kept in memory for Windows to copy from (layer 3): a 32-bit bitmap, its rows from the top down and its pixels
;; premultiplied BGRA, selected into a device context of its own.
;;
;;   (surface-for old frame)          a surface of the frame's size: old, or a new one in its place, with old (or #f) freed
;;   (surface-copy! s frame damage)   copies the damaged rectangles of a frame of pixels, or all of it where damage is #f -> the RECTs
;;                                    they are in s
;;   (surface-argb s x y)             a pixel as (list alpha red green blue), or #f outside it (tests)
;;   (free-surface! s)
;;   (make-dib wide high)             such a bitmap alone -> (values HBITMAP pointer); the caller deletes it
(require ffi/unsafe racket/math "ffi.rkt" "../../base/geom.rkt"
         (only-in "../../drawing/drawing-backend.rkt" frame-wide frame-high frame-scale frame-pointer frame-stride))
(provide surface-for surface-copy! surface-argb free-surface! make-dib
         surface-dc surface-wide surface-high)

(struct surface (dc bitmap replaced bits wide high))   ; replaced: what the context held before

(define (make-dib wide high)
  (define header (make-BITMAPINFOHEADER (ctype-sizeof _BITMAPINFOHEADER) wide (- high) 1 32 BI_RGB 0 0 0 0 0))
  (define-values (bitmap bits) (CreateDIBSection #f header DIB_RGB_COLORS #f 0))
  (unless bitmap (error 'make-dib "CreateDIBSection failed: ~a" (GetLastError)))
  (values bitmap bits))

(define (surface-for old f)
  (define-values (wide high) (values (frame-wide f) (frame-high f)))
  (cond
    [(and old (= wide (surface-wide old)) (= high (surface-high old))) old]
    [else
     (when old (free-surface! old))
     (define-values (bitmap bits) (make-dib wide high))
     (define dc (CreateCompatibleDC #f))
     (surface dc bitmap (SelectObject dc bitmap) bits wide high)]))
(define (free-surface! s)
  (SelectObject (surface-dc s) (surface-replaced s))
  (DeleteObject (surface-bitmap s))
  (DeleteDC (surface-dc s))
  (void))

(define (surface-copy! s f damage)
  (define k (frame-scale f))
  (define-values (row stride) (values (* 4 (surface-wide s)) (frame-stride f)))
  (begin0
    (for/list ([d (in-list (or damage (list (rect 0 0 (/ (surface-wide s) k) (/ (surface-high s) k)))))])
      (define-values (x0 y0) (values (max 0 (exact-floor (* k (rect-x d)))) (max 0 (exact-floor (* k (rect-y d))))))
      (define x1 (max x0 (min (surface-wide s) (exact-ceiling (* k (rect-right d))))))
      (define y1 (max y0 (min (surface-high s) (exact-ceiling (* k (rect-bottom d))))))
      (for ([y (in-range y0 y1)])
        (memcpy (surface-bits s) (+ (* y row) (* 4 x0)) (frame-pointer f) (+ (* y stride) (* 4 x0)) (* 4 (- x1 x0))))
      (make-RECT x0 y0 x1 y1))
    (GdiFlush)))

(define (surface-argb s x y)
  (and (< -1 x (surface-wide s)) (< -1 y (surface-high s))
       (for/list ([i (in-list '(3 2 1 0))]) (ptr-ref (surface-bits s) _uint8 (+ (* 4 (+ (* y (surface-wide s)) x)) i)))))
