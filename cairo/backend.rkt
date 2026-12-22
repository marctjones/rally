#lang racket/base
;; The drawing backend (private/drawing-backend.rkt) that is Cairo and Pango, as racket/draw loads them (layer 0). Every
;; module of Rally's that requires racket/draw is in this folder.
;;
;;   (open-cairo)   -> the backend. A procedure, so that racket/draw is loaded only when Cairo is asked for
(require racket/class (only-in racket/contract/base contract-out [-> -->]) racket/draw racket/draw/unsafe/cairo racket/draw/unsafe/cairo-lib
         (only-in ffi/unsafe get-ffi-obj _fun -> _pointer _double _int _string/utf-8 _void)
         (only-in racket/draw/private/local in-cairo-context)
         "../geom.rkt" "../picture.rkt" (submod "../picture.rkt" stored) "../private/drawing-backend.rkt"
         "bitmap.rkt" "fonts.rkt" "objects.rkt" "paint.rkt" "text.rkt")
(provide (contract-out [open-cairo (--> drawing-backend?)]))

;; A frame's own is its bitmap%.
(define (make-cairo-frame wide high scale transparent? kinds [old #f])
  (define image (make-pixel-bitmap wide high scale #:opaque? (not transparent?)))
  (define surface (send image get-handle))
  (frame cairo-backend wide high scale transparent? 'pixels
         (cairo_image_surface_get_data* surface) (cairo_image_surface_get_stride surface) image))

(define (paint f ops clear)
  (define image (frame-own f))
  (define dc (new bitmap-dc% [bitmap image]))
  (send dc set-smoothing 'aligned)
  (for ([r (in-list clear)]) (clear-area! dc r))
  (paint-list! dc ops (rect 0 0 (/ (frame-wide f) (frame-scale f)) (/ (frame-high f) (frame-scale f))))
  (cairo_surface_flush (send image get-handle))
  #t)

;; #f when racket/draw does not know what is there
(define (read-picture bs)
  (define image (with-handlers ([exn:fail? (lambda (e) #f)]) (read-bitmap (open-input-bytes bs) 'unknown/alpha)))
  (and image (send image ok?) (bitmap->picture image)))
(define (write-picture p format)
  (define out (open-output-bytes))
  (send (picture-object (picture-at-scale p 1)) save-file out format)
  (get-output-bytes out))

;; what racket/draw/unsafe/cairo does not bind; the lock is the one it takes for its own calls
(define set-page-size! (get-ffi-obj 'cairo_pdf_surface_set_size cairo-lib (_fun #:lock-name "cairo-lock" _pointer _double _double -> _void)))
(define set-metadata! (get-ffi-obj 'cairo_pdf_surface_set_metadata cairo-lib (_fun #:lock-name "cairo-lock" _pointer _int _string/utf-8 -> _void)
                                   (lambda () void)))       ; before Cairo 1.16
(define title-metadata 0)
(define (write-pdf pages title)
  (define out (open-output-bytes))
  (define setup (new ps-setup%))
  (send setup set-scaling 1 1)
  (send setup set-margin 0 0)
  (define dc
    (parameterize ([current-ps-setup setup])
      (new pdf-dc% [interactive #f] [as-eps #f] [use-paper-bbox #f] [output out]
           [width (if (null? pages) 1 (pdf-page-width (car pages)))] [height (if (null? pages) 1 (pdf-page-height (car pages)))])))
  (send dc start-doc title)      ; which only shows in a window
  (define (with-surface act) (send dc in-cairo-context (lambda (cr) (act (cairo_get_target cr)))))
  (with-surface (lambda (s) (set-metadata! s title-metadata title)))
  (for ([p (in-list pages)])
    (define w (pdf-page-width p)) (define h (pdf-page-height p))
    (send dc start-page)
    (with-surface (lambda (s) (set-page-size! s (exact->inexact w) (exact->inexact h))))
    (send dc set-smoothing 'smoothed)      ; no pixels to be put on
    (paint-list! dc (pdf-page-ops p) (rect 0 0 w h))
    (send dc end-page))
  (send dc end-doc)
  (get-output-bytes out))

(define cairo-backend
  (drawing-backend engine
                   (if (eq? (system-type) 'macosx) '() '(font-features))   ; the Pango racket/draw has for macOS is too old
                   (lambda () (get-face-list))
                   (lambda (path family) (register-font-file! path))
                   shape read-picture write-picture make-cairo-frame paint pixel-frame->picture write-pdf))
(define (open-cairo) cairo-backend)
