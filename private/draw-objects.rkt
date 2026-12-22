#lang racket/base
;; Rally's drawing values (color.rkt, font.rkt, path.rkt, picture.rkt) as the racket/draw objects that say the same
;; (layer 0), for the modules that draw with Cairo and Pango and for nothing else.
;;
;;   (color-object c)      rgba -> color%
;;   (path-object p)       path -> dc-path%
;;   (picture-object p)    picture -> bitmap%, only to be drawn from
;;   (bitmap->picture bm)  the pixels of a bitmap%, copied
;;   (font-family-names f)  a font's families, a kind as the name of the font racket/draw has for it
;;
;; What is made is kept for as long as the value is.
(require racket/class racket/contract/base racket/draw racket/draw/unsafe/cairo (only-in ffi/unsafe memcpy ptr-add)
         "../color.rkt" "../font.rkt" "../path.rkt" "../picture.rkt" (submod "../picture.rkt" stored) "surface-bitmap.rkt")
(provide
 (contract-out
  [color-object (-> rgba? (is-a?/c color%))]
  [path-object (-> drawing-path? (is-a?/c dc-path%))]
  [picture-object (-> picture? (is-a?/c bitmap%))]
  [bitmap->picture (-> (is-a?/c bitmap%) picture?)]
  [font-family-names (-> font? (listof string?))]))

(define-syntax-rule (define-kept (name v) body ...)
  (define name (let ([made (make-weak-hasheq)]) (lambda (v) (hash-ref! made v (lambda () body ...))))))

(define-kept (color-object c) (make-color (rgba-red c) (rgba-green c) (rgba-blue c) (rgba-alpha c)))

(define-kept (path-object p)
  (define object (new dc-path%))
  (for ([s (in-list (path-steps p))])
    (case (car s)
      [(move) (send/apply object move-to (cdr s))]
      [(line) (send/apply object line-to (cdr s))]
      [(curve) (send/apply object curve-to (cdr s))]
      [(close) (send object close)]))
  object)

;; A picture is stored as a Cairo image is, but for the end of each row, where Cairo may leave room.
(define (copy-rows! to to-stride from from-stride wide high)
  (for ([y (in-range high)]) (memcpy (ptr-add to (* y to-stride)) (ptr-add from (* y from-stride)) (* 4 wide))))
(define-kept (picture-object p)
  (define wide (picture-wide p)) (define high (picture-high p))
  (define object (make-pixel-bitmap wide high (picture-scale p)))
  (define surface (send object get-handle))
  (cairo_surface_flush surface)
  (copy-rows! (cairo_image_surface_get_data* surface) (cairo_image_surface_get_stride surface) (picture-stored p) (* 4 wide) wide high)
  (cairo_surface_mark_dirty surface)
  object)
(define (bitmap->picture bm)
  (define scale (send bm get-backing-scale))
  (define (pixels v) (max 1 (inexact->exact (ceiling (* scale v)))))
  (define wide (pixels (send bm get-width))) (define high (pixels (send bm get-height)))
  ;; drawn on an image of a known format, pixel on pixel: a bitmap% may keep its alpha apart, or have none
  (define copy (make-pixel-bitmap wide high scale))
  (define dc (new bitmap-dc% [bitmap copy]))
  (void (send dc draw-bitmap bm 0 0))
  (define surface (send copy get-handle))
  (cairo_surface_flush surface)
  (define stored (make-bytes (* 4 wide high)))
  (copy-rows! stored (* 4 wide) (cairo_image_surface_get_data* surface) (cairo_image_surface_get_stride surface) wide high)
  (stored->picture wide high scale stored))

(define (font-family-names f)
  (for/list ([family (in-list (font-families f))])
    (if (string? family)
        family
        (let ([like (make-font #:family (case family [(monospace) 'modern] [(serif) 'roman] [(sans-serif) 'swiss] [else 'system]))])
          (send the-font-name-directory get-screen-name (send like get-font-id) 'normal 'normal)))))
