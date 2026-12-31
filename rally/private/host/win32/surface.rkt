#lang racket/base
;; What a window shows, kept in memory for Windows to copy from (layer 3): a 32-bit bitmap, its rows from the top down and its pixels
;; premultiplied BGRA, selected into a device context of its own. The driver draws on that memory, so a frame is not copied (rally #765).
;;
;;   (make-surface wide high)         a surface of that many pixels, which hold anything
;;   (surface-pixels s)               its memory for a frame, as (cons pointer stride)
;;   (surface-for old next frame)     the one that shows the frame: next when the frame was drawn on it, old when it has the frame's size, or a new one.
;;                                    old and next may be #f. Whichever is not it goes
;;   (surface-show! s frame damage)   -> the RECTs of the damaged rectangles, or of all of it where damage is #f. Of a frame on other memory they are copied
;;   (surface-argb s x y)             a pixel as (list alpha red green blue), or #f outside it (tests)
;;   (let-go-of-surface! s)           Windows copies from it no more. The driver may still draw there in this turn, so its memory goes by
;;   (free-what-was-let-go!)          which the driver's next turn calls
;;   (free-surface! s)                its memory too, at once: no frame is on it that anybody uses
;;   (make-dib wide high)             such a bitmap alone -> (values HBITMAP pointer); the caller deletes it
(require ffi/unsafe racket/math "ffi.rkt" "../../base/geom.rkt"
         (only-in "../../drawing/drawing-backend.rkt" frame-wide frame-high frame-scale frame-pointer frame-stride))
(provide make-surface surface-pixels surface-for surface-show! surface-argb let-go-of-surface! free-what-was-let-go! free-surface! make-dib
         surface-dc surface-wide surface-high)

(struct surface (dc bitmap replaced bits wide high))   ; replaced: what the context held before

(define (make-dib wide high)
  (define header (make-BITMAPINFOHEADER (ctype-sizeof _BITMAPINFOHEADER) wide (- high) 1 32 BI_RGB 0 0 0 0 0))
  (define-values (bitmap bits) (CreateDIBSection #f header DIB_RGB_COLORS #f 0))
  (unless bitmap (error 'make-dib "CreateDIBSection failed: ~a" (GetLastError)))
  (values bitmap bits))

(define (make-surface wide high)
  (define-values (bitmap bits) (make-dib wide high))
  (define dc (CreateCompatibleDC #f))
  (surface dc bitmap (SelectObject dc bitmap) bits wide high))
(define (surface-pixels s) (cons (surface-bits s) (* 4 (surface-wide s))))
(define (surface-of? s f) (and s (eq? (surface-bits s) (frame-pointer f))))
(define (surface-for old next f)
  (define s (cond [(surface-of? next f) next]
                  [(and old (= (frame-wide f) (surface-wide old)) (= (frame-high f) (surface-high old))) old]
                  [else (make-surface (frame-wide f) (frame-high f))]))
  (when (and old (not (eq? s old))) (free-surface! old))
  (when (and next (not (eq? s next))) (let-go-of-surface! next))
  s)
(define let-go-of '())   ; their bitmaps
(define (let-go-of-surface! s)
  (SelectObject (surface-dc s) (surface-replaced s))
  (DeleteDC (surface-dc s))
  (set! let-go-of (cons (surface-bitmap s) let-go-of)))
(define (free-what-was-let-go!)
  (for-each DeleteObject let-go-of)
  (set! let-go-of '()))
(define (free-surface! s)
  (SelectObject (surface-dc s) (surface-replaced s))
  (DeleteObject (surface-bitmap s))
  (DeleteDC (surface-dc s))
  (void))

(define (surface-show! s f damage)
  (define theirs? (not (surface-of? s f)))
  (define k (frame-scale f))
  (define-values (row stride) (values (* 4 (surface-wide s)) (frame-stride f)))
  (begin0
    (for/list ([d (in-list (or damage (list (rect 0 0 (/ (surface-wide s) k) (/ (surface-high s) k)))))])
      (define-values (x0 y0) (values (max 0 (exact-floor (* k (rect-x d)))) (max 0 (exact-floor (* k (rect-y d))))))
      (define x1 (max x0 (min (surface-wide s) (exact-ceiling (* k (rect-right d))))))
      (define y1 (max y0 (min (surface-high s) (exact-ceiling (* k (rect-bottom d))))))
      (when theirs?
        (for ([y (in-range y0 y1)])
          (memcpy (surface-bits s) (+ (* y row) (* 4 x0)) (frame-pointer f) (+ (* y stride) (* 4 x0)) (* 4 (- x1 x0)))))
      (make-RECT x0 y0 x1 y1))
    (GdiFlush)))

(define (surface-argb s x y)
  (and (< -1 x (surface-wide s)) (< -1 y (surface-high s))
       (for/list ([i (in-list '(3 2 1 0))]) (ptr-ref (surface-bits s) _uint8 (+ (* 4 (+ (* y (surface-wide s)) x)) i)))))
