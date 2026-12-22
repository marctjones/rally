#lang racket/base
;; A bitmap to draw a window's frame on, made fast. racket/draw's own make-bitmap fills the new one a byte at a time in a
;; Racket loop: at 1200x800 points and scale 2 that is 15 million steps, about 40 ms, for each step of a resize, before
;; the first pixel of the frame is drawn (rally #257). Here cairo fills it.
;;
;;   (make-surface-bitmap w h #:alpha? #f #:backing-scale 1.0)  -> bitmap%, white, or clear with alpha?
;;   (make-pixel-bitmap wide high scale)                        -> bitmap%, clear, of wide x high of its own pixels, whatever the scale
;;
;; It is racket/draw's "alternate kind" of bitmap, whose surface is made elsewhere, as racket/gui's are: it is drawn on,
;; drawn and presented like any other. Its pixels are read (get-argb-pixels) through a copy, so what is read more than
;; drawn is better off with make-bitmap.
(require racket/class racket/contract/base ffi/unsafe/atomic racket/draw racket/draw/unsafe/cairo
         (only-in racket/draw/private/bitmap make-alternate-bitmap-kind)
         (only-in racket/draw/private/local get-cairo-surface get-cairo-alpha-surface release-bitmap-storage))
(provide (contract-out
          [make-surface-bitmap (->* (exact-positive-integer? exact-positive-integer?)
                                    (#:alpha? any/c #:backing-scale (and/c real? positive?))
                                    (is-a?/c bitmap%))]
          [make-pixel-bitmap (-> exact-positive-integer? exact-positive-integer? (and/c real? positive?) (is-a?/c bitmap%))]
          [surface-bitmap? (-> any/c boolean?)]))

(define surface-bitmap%
  (class bitmap%
    (init w h with-alpha? scale wide high)   ; w x h logical pixels, wide x high of its own
    (define alpha? (and with-alpha? #t))
    (define surface (cairo_image_surface_create CAIRO_FORMAT_ARGB32 wide high))   ; clear, as cairo makes it
    (unless alpha?
      (define cr (cairo_create surface))
      (cairo_set_source_rgba cr 1.0 1.0 1.0 1.0)
      (cairo_paint cr)
      (cairo_destroy cr))
    (super-make-object (make-alternate-bitmap-kind w h (* 1.0 scale)))
    (define/override (ok?) (and surface #t))
    (define/override (is-color?) #t)
    (define/override (has-alpha-channel?) alpha?)
    (define/override (get-handle) surface)
    (define/override (get-cairo-surface) (or surface (super get-cairo-surface)))
    (define/override (get-cairo-alpha-surface) (if (and alpha? surface) surface (super get-cairo-alpha-surface)))
    (define/override (release-bitmap-storage)
      (start-atomic)
      (define s surface)
      (set! surface #f)
      (when s (cairo_surface_destroy s))
      (end-atomic))))

(define (surface-bitmap? v) (is-a? v surface-bitmap%))
(define (make-surface-bitmap w h #:alpha? [alpha? #f] #:backing-scale [scale 1.0])
  (define (pixels v) (max 1 (inexact->exact (ceiling (* scale v)))))
  (make-object surface-bitmap% w h alpha? scale (pixels w) (pixels h)))
(define (make-pixel-bitmap wide high scale)
  (define (logical n) (max 1 (inexact->exact (ceiling (/ n scale)))))
  (make-object surface-bitmap% (logical wide) (logical high) #t scale wide high))
