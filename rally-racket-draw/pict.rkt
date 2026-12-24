#lang racket/base
;; Picts (#353): Racket's `pict` library in Rally.
;;
;;   (pict-view (standard-fish 100 50) #:name "A fish")          an element that shows a pict
;;   (pict-view (lambda (w h) (filled-rectangle w h)) #:grow 1)  one made for the room there is, and again when that changes
;;   (replace-range 2 7 (inline-pict p #:name "A fish"))         a pict in a text view's text
;;   (pict->picture p #:scale 2)                                 a picture, for anything else that takes one
;;
;; A view draws its pict with as many pixels as the display has. Lines and text that the pict gives no colour take the
;; element's foreground, so they can be read in a dark theme too.
(require racket/contract/base (only-in pict pict-width pict-height draw-pict) (only-in pict/convert pict-convertible? pict-convert)
         "../rally/draw.rkt" "../rally/element.rkt" (only-in "../rally/editor.rkt" inline-view inline-view?) "private/drawn.rkt")
(provide
 pict-view pict-view-type
 (contract-out
  [pict-view? (-> any/c boolean?)]
  [pict->picture (->* (pict-convertible?) (#:scale (and/c rational? (>/c 0)) #:color color/c) picture?)]
  [inline-pict (->* (pict-convertible?) (#:name (or/c #f string?) #:key any/c) inline-view?)]))

(define (pict->picture p #:scale [scale 1] #:color [color "black"])
  (define made (pict-convert p))
  (drawn-picture (pict-width made) (pict-height made) scale color (lambda (dc) (draw-pict made dc 0 0))))

(define made-for-room/c (takes/c (-> exact-positive-integer? exact-positive-integer? pict-convertible?)))

(define-element pict-view
  #:properties (append look-properties
                (properties [pict #f measure paint #:contract (or/c #f pict-convertible? made-for-room/c)]))
  #:content 'pict
  #:intrinsic (lambda (el)
                (define p (property el 'pict))
                (cond [(not p) (size 0 0)]
                      [(pict-convertible? p) (let ([made (pict-convert p)]) (size (pict-width made) (pict-height made)))]
                      [else (size 320 240)]))
  #:paint (lambda (el g w h)
            (define given (property el 'pict))
            (define (whole v) (max 1 (inexact->exact (floor v))))
            (define p (if (or (not given) (pict-convertible? given)) given (given (whole w) (whole h))))
            (when p
              (define shown (pict->picture p #:scale (gfx-backing-scale g) #:color (look-ref (element-look el) 'foreground)))
              (define-values (pw ph) (picture-size shown))
              (draw-on-pixels! g shown (/ (- w pw) 2) (/ (- h ph) 2))))
  #:hit (lambda (el x y) (and (property el 'tooltip) #t))
  #:role 'image)

;; An element, and not an image, because a decoration does not know the display's resolution. key: a text view tells its
;; elements apart by it, so a pict that stands in one text twice needs a key for each place.
(define (inline-pict p #:name [name #f] #:key [key p])
  (inline-view (inputs pict-view-type #:key key #:name name p)))
