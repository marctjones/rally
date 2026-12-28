#lang racket/base
;; How many pixels to the inch a picture's file says it has (layer 0; rally #614), read from its header and written into it. Pure.
;;
;;   (file-scale bs)              how many of its pixels go to a logical one: 2 or 3 for a file that says so, as a screenshot of a sharp screen
;;                                does, else 1. In a PNG, a JPEG or a BMP
;;   (with-file-scale bs scale)   the bytes of a PNG or a JPEG, as an encoder made them, that say it
;;   (picture-pixels-per-metre scale)   what a file that counts by the metre says for a scale
;;
;; A screen has 72 pixels to the inch by a Mac's count and 96 by the others'. Another number is a scanner's, a camera's or a printer's, and says
;; nothing of a screen. What is read may be anybody's, so it is only looked at inside its bounds.
(require "../base/contract.rkt" "png.rkt")
(provide (contract-out [file-scale (-> bytes? (or/c 1 2 3))]
                       [picture-pixels-per-metre (-> (and/c real? positive?) exact-positive-integer?)]
                       [with-file-scale (-> bytes? (and/c real? positive?) bytes?)]))

(define metre 0.0254)     ; an inch in metres
(define (file-scale bs)
  (define inch (or (png-inch bs) (bmp-inch bs) (jpeg-inch bs)))
  (define (near? n) (and inch (< (abs (- inch n)) 1)))
  (cond [(or (near? 144) (near? 192)) 2] [(or (near? 216) (near? 288)) 3] [else 1]))

(define (has? bs to) (<= to (bytes-length bs)))
(define (starts? bs with [at 0]) (and (has? bs (+ at (bytes-length with))) (equal? (subbytes bs at (+ at (bytes-length with))) with)))
;; the number when it is the same both ways and above 0
(define (one-number a b) (and (= a b) (> a 0) a))

;; The chunk pHYs, which stands before the pixels (PNG specification, 11.3.4.3).
(define (png-inch bs)
  (define (u32 at) (integer-bytes->integer bs #f #t at (+ at 4)))
  (and (starts? bs #"\211PNG\r\n\32\n")
       (let next ([at 8])
         (cond [(or (not (has? bs (+ at 12))) (starts? bs #"IDAT" (+ at 4))) #f]
               [(and (starts? bs #"pHYs" (+ at 4)) (= (u32 at) 9) (has? bs (+ at 21)))
                (define said (and (= (bytes-ref bs (+ at 16)) 1) (one-number (u32 (+ at 8)) (u32 (+ at 12)))))
                (and said (* said metre))]
               [else (next (+ at 12 (u32 at)))]))))
;; biXPelsPerMeter and biYPelsPerMeter, in a header that is long enough to have them
(define (bmp-inch bs)
  (and (starts? bs #"BM") (has? bs 46) (>= (integer-bytes->integer bs #f #f 14 18) 40)
       (let ([said (one-number (integer-bytes->integer bs #t #f 38 42) (integer-bytes->integer bs #t #f 42 46))]) (and said (* said metre)))))
;; The part JFIF, which comes first where there is one: its unit is 1 for an inch and 2 for a centimetre.
(define (jfif? bs) (and (starts? bs #"\377\330\377\340") (starts? bs #"JFIF\0" 6) (has? bs 18)))
(define (jpeg-inch bs)
  (and (jfif? bs)
       (let ([said (one-number (integer-bytes->integer bs #f #t 14 16) (integer-bytes->integer bs #f #t 16 18))])
         (and said (case (bytes-ref bs 13) [(1) said] [(2) (* 2.54 said)] [else #f])))))

(define (within v most) (max 1 (min most (inexact->exact (round v)))))
(define (picture-pixels-per-metre scale) (within (/ (* 72 scale) metre) (sub1 (expt 2 31))))
(define (with-file-scale bs scale)
  (cond
    [(= scale 1) bs]
    [(starts? bs #"\211PNG\r\n\32\n")
     (define said (integer->integer-bytes (picture-pixels-per-metre scale) 4 #f #t))
     (define after-header 33)     ; the signature, and IHDR with its 13 bytes
     (bytes-append (subbytes bs 0 after-header) (png-chunk #"pHYs" (bytes-append said said #"\1")) (subbytes bs after-header))]
    [(jfif? bs)
     (define said (integer->integer-bytes (within (* 72 scale) 65535) 2 #f #t))
     (bytes-append (subbytes bs 0 13) #"\1" said said (subbytes bs 18))]
    [else bs]))
