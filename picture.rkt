#lang racket/base
;; A picture (layer 0; docs/DESIGN.md §6 "Drawing values"): pixels and their size, which cannot change. A program gets one
;; from a file (gfx.rkt's read-picture), from drawing (render-picture) or from pixels it has. Pure.
;;
;;   (picture-size p)                          width and height, in logical pixels, as two values
;;   (picture-scale p)                         how many of its own pixels there are to a logical one
;;   (pixels->picture w h bytes #:scale 1)     from w x h pixels, row by row: red, green, blue and alpha, a byte each
;;   (picture-pixels p)                        -> w, h and such bytes. Where a pixel lets the ground through, its colour may
;;                                             come back a little different
;;
;; For a backend, as (submod "picture.rkt" stored): the pixels as they are kept, which is as every backend's frames are,
;; blue, green, red and alpha, each colour already multiplied by the alpha.
(require racket/contract/base file/convertible "private/png.rkt")
(define count/c exact-positive-integer?)
(define scale/c (and/c rational? (>/c 0)))
(define (as-long-as w h) (flat-named-contract (format "~a bytes" (* 4 w h)) (lambda (bs) (and (bytes? bs) (= (bytes-length bs) (* 4 w h))))))
(provide
 (contract-out
  [picture? (-> any/c boolean?)]
  [picture-size (-> picture? (values scale/c scale/c))]
  [picture-scale (-> picture? scale/c)]
  [pixels->picture (->i ([w count/c] [h count/c] [pixels (w h) (as-long-as w h)]) (#:scale [scale scale/c]) [p picture?])]
  [picture-pixels (-> picture? (values count/c count/c bytes?))]))
(module+ stored
  (provide
   (contract-out
    [stored->picture (->i ([w count/c] [h count/c] [scale scale/c] [stored (w h) (as-long-as w h)]) [p picture?])]
    [picture-wide (-> picture? count/c)]
    [picture-high (-> picture? count/c)]
    [picture-stored (-> picture? bytes?)]
    [picture-at-scale (-> picture? scale/c picture?)])))

;; A whole scale is exact, so a picture at one has an exact size.
(struct picture (wide high scale stored)
  #:guard (lambda (wide high scale stored who) (values wide high (if (integer? scale) (inexact->exact scale) scale) stored))
  #:property prop:custom-write (lambda (p out mode) (fprintf out "#<picture ~ax~a>" (picture-wide p) (picture-high p)))
  ;; shown as an image where Racket shows values so
  #:property prop:convertible
  (lambda (p kind default)
    (if (eq? kind 'png-bytes) (let-values ([(w h pixels) (picture-pixels p)]) (png-bytes w h pixels)) default))
  #:property prop:equal+hash
  (list (lambda (a b equal?)
          (and (= (picture-wide a) (picture-wide b)) (= (picture-high a) (picture-high b)) (= (picture-scale a) (picture-scale b))
               (bytes=? (picture-stored a) (picture-stored b))))
        (lambda (p hash) (hash (list (picture-wide p) (picture-high p) (picture-stored p))))
        (lambda (p hash) (hash (list (picture-high p) (picture-wide p))))))

;; stored: bytes nobody else holds
(define (stored->picture w h scale stored) (picture w h scale stored))
;; the same pixels, more or fewer of them to a logical one
(define (picture-at-scale p scale) (picture (picture-wide p) (picture-high p) scale (picture-stored p)))
(define (picture-size p) (values (/ (picture-wide p) (picture-scale p)) (/ (picture-high p) (picture-scale p))))

(define (pixels->picture w h pixels #:scale [scale 1])
  (define stored (make-bytes (* 4 w h)))
  (for ([i (in-range 0 (* 4 w h) 4)])
    (define a (bytes-ref pixels (+ i 3)))
    (define (times-alpha v) (quotient (+ (* v a) 127) 255))
    (bytes-set! stored i (times-alpha (bytes-ref pixels (+ i 2))))
    (bytes-set! stored (+ i 1) (times-alpha (bytes-ref pixels (+ i 1))))
    (bytes-set! stored (+ i 2) (times-alpha (bytes-ref pixels i)))
    (bytes-set! stored (+ i 3) a))
  (picture w h scale stored))
(define (picture-pixels p)
  (define stored (picture-stored p))
  (define pixels (make-bytes (bytes-length stored)))
  (for ([i (in-range 0 (bytes-length stored) 4)])
    (define a (bytes-ref stored (+ i 3)))
    (define (without-alpha v) (if (zero? a) 0 (min 255 (quotient (+ (* v 255) (quotient a 2)) a))))
    (bytes-set! pixels i (without-alpha (bytes-ref stored (+ i 2))))
    (bytes-set! pixels (+ i 1) (without-alpha (bytes-ref stored (+ i 1))))
    (bytes-set! pixels (+ i 2) (without-alpha (bytes-ref stored i)))
    (bytes-set! pixels (+ i 3) a))
  (values (picture-wide p) (picture-high p) pixels))

(module+ test
  (require rackunit)
  (define bs (bytes 200 100 50 255  0 0 0 0  255 0 0 128  9 8 7 255))
  (define p (pixels->picture 2 2 bs #:scale 2))
  (define-values (w h back) (picture-pixels p))
  (check-equal? (list w h back) (list 2 2 bs))
  (check-equal? (call-with-values (lambda () (picture-size p)) list) '(1 1))
  (check-equal? p (pixels->picture 2 2 bs #:scale 2))
  (check-not-equal? p (pixels->picture 2 2 bs))
  (check-equal? (format "~a" p) "#<picture 2x2>"))
