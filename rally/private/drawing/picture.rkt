#lang racket/base
;; A picture (layer 0; docs/DESIGN.md §6 "Drawing values"): pixels and their size, which cannot change. A program gets one
;; from a file (gfx.rkt's read-picture), from drawing (render-picture) or from pixels it has. Pure.
;;
;;   (picture-size p)                          width and height, in logical pixels, as two values
;;   (picture-scale p)                         how many of its own pixels there are to a logical one
;;   (pixels->picture w h bytes #:scale 1)     from w x h pixels, row by row: red, green, blue and alpha, a byte each
;;       #:stored? #t: they are as a picture keeps them (below), and immutable ones are kept and not copied
;;   (picture-pixels p)                        -> w, h and such bytes. Where a pixel lets the ground through, its colour may
;;                                             come back a little different
;;
;; For a backend, as (submod "picture.rkt" stored): the pixels as they are kept, which is as every backend's frames are,
;; blue, green, red and alpha, each colour already multiplied by the alpha. A backend that has made a copy of its own to draw from takes a
;; large picture's pixels over, so that they are in memory once (rally #675):
;;
;;   (picture-stored p)              the pixels, as bytes; new ones each time, read back, when a backend has them
;;   (picture-held p)                what has them. Pictures that differ only in scale share it, and a backend knows its copy by it
;;   (picture-file p)                the JPEG file it was read from: a page of a PDF is given that, as good as it was and far smaller than the
;;                                   pixels (rally #763). 'apart when a stranger's file was read in another program, since this one should not read it
;;                                   either: the page gets the pixels as a new JPEG. #f for any other picture
;;   (from-file p file)
;;   (hold-elsewhere! p read-back)   lets go of the bytes. (read-back) -> the same ones again, from any thread, as long as p is there
(require racket/unsafe/ops racket/contract/base file/convertible "png.rkt")
(define count/c exact-positive-integer?)
(define scale/c (and/c rational? (>/c 0)))
(define (as-long-as w h) (flat-named-contract (format "~a bytes" (* 4 w h)) (lambda (bs) (and (bytes? bs) (= (bytes-length bs) (* 4 w h))))))
(provide
 (contract-out
  [picture? (-> any/c boolean?)]
  [picture-size (-> picture? (values scale/c scale/c))]
  [picture-scale (-> picture? scale/c)]
  [pixels->picture (->i ([w count/c] [h count/c] [pixels (w h) (as-long-as w h)]) (#:scale [scale scale/c] #:stored? [stored? any/c]) [p picture?])]
  [picture-pixels (-> picture? (values count/c count/c bytes?))]))
(module+ stored
  (provide
   (contract-out
    [stored->picture (->i ([w count/c] [h count/c] [scale scale/c] [stored (w h) (as-long-as w h)]) [p picture?])]
    [picture-wide (-> picture? count/c)]
    [picture-high (-> picture? count/c)]
    [picture-stored (-> picture? bytes?)]
    [picture-held (-> picture? held?)]
    [picture-file (-> picture? (or/c #f 'apart bytes?))]
    [from-file (-> picture? (or/c 'apart (and/c bytes? immutable?)) picture?)]
    [hold-elsewhere! (-> picture? (-> bytes?) void?)]
    [picture-at-scale (-> picture? scale/c picture?)])))

;; A whole scale is exact, so a picture at one has an exact size.
;; what has the pixels: bytes, or a procedure that reads them back. some: a few of the bytes, from when it is a procedure, which tell most
;; pictures apart: a program that shows one new picture after another has each compared with the last
(struct held ([pixels #:mutable] [some #:mutable] file) #:authentic)
(struct picture (wide high scale held)
  #:guard (lambda (wide high scale held who) (values wide high (if (integer? scale) (inexact->exact scale) scale) held))
  #:property prop:custom-write (lambda (p out mode) (fprintf out "#<picture ~ax~a>" (picture-wide p) (picture-high p)))
  ;; shown as an image where Racket shows values so
  #:property prop:convertible
  (lambda (p kind default)
    (if (eq? kind 'png-bytes) (let-values ([(w h pixels) (picture-pixels p)]) (png-bytes w h pixels)) default))
  #:property prop:equal+hash
  (list (lambda (a b equal?)
          (and (= (picture-wide a) (picture-wide b)) (= (picture-high a) (picture-high b)) (= (picture-scale a) (picture-scale b))
               (same-pixels? a b)))
        (lambda (p hash) (hash (list (picture-wide p) (picture-high p) (picture-stored p))))
        (lambda (p hash) (hash (list (picture-high p) (picture-wide p))))))

;; stored: bytes nobody else holds
(define (stored->picture w h scale stored) (picture w h scale (held stored #f #f)))
(define (picture-file p) (held-file (picture-held p)))
(define (from-file p file) (picture (picture-wide p) (picture-high p) (picture-scale p) (held (picture-stored p) #f file)))
(define (picture-stored p)
  (define pixels (held-pixels (picture-held p)))
  (if (bytes? pixels) pixels (pixels)))
(define (hold-elsewhere! p read-back)
  (define h (picture-held p))
  (set-held-some! h (some-of h))
  (set-held-pixels! h read-back))
(define (some-of h)
  (or (held-some h)
      (let* ([pixels (held-pixels h)] [n (bytes-length pixels)])
        (apply bytes (for/list ([i (in-range 0 n (max 1 (quotient n 1021)))]) (bytes-ref pixels i))))))
(define (same-pixels? a b)
  (define ha (picture-held a)) (define hb (picture-held b))
  (or (eq? ha hb)
      (and (or (and (bytes? (held-pixels ha)) (bytes? (held-pixels hb))) (bytes=? (some-of ha) (some-of hb)))
           (bytes=? (picture-stored a) (picture-stored b)))))
;; the same pixels, more or fewer of them to a logical one
(define (picture-at-scale p scale) (picture (picture-wide p) (picture-high p) scale (picture-held p)))
(define (picture-size p) (values (/ (picture-wide p) (picture-scale p)) (/ (picture-high p) (picture-scale p))))

;; The loop has unsafe operations, which halve the time that a large picture takes (rally #586); so the length is looked at here too, whoever calls.
(define (pixels->picture w h pixels #:scale [scale 1] #:stored? [stored? #f])
  (define n (* 4 w h))
  (unless (= n (bytes-length pixels)) (raise-arguments-error 'pixels->picture "not four bytes for each pixel" "width" w "height" h "bytes" (bytes-length pixels)))
  (stored->picture w h scale (cond [(not stored?) (stored-of pixels n)] [(immutable? pixels) pixels] [else (bytes-copy pixels)])))
(define (stored-of pixels n)
  (define stored (make-bytes n))
  (let loop ([i 0])
    (when (unsafe-fx< i n)
      (define-values (r g b a)
        (values (unsafe-bytes-ref pixels i) (unsafe-bytes-ref pixels (unsafe-fx+ i 1)) (unsafe-bytes-ref pixels (unsafe-fx+ i 2)) (unsafe-bytes-ref pixels (unsafe-fx+ i 3))))
      (define-syntax-rule (put! blue green red)
        (begin (unsafe-bytes-set! stored i blue) (unsafe-bytes-set! stored (unsafe-fx+ i 1) green)
               (unsafe-bytes-set! stored (unsafe-fx+ i 2) red) (unsafe-bytes-set! stored (unsafe-fx+ i 3) a)))
      ;; (quotient (+ (* v a) 127) 255) for every two bytes, without a division
      (define-syntax-rule (times-alpha v)
        (let ([x (unsafe-fx+ (unsafe-fx* v a) 127)]) (unsafe-fxrshift (unsafe-fx+ x (unsafe-fx+ 1 (unsafe-fxrshift x 8))) 8)))
      (cond [(unsafe-fx= a 255) (put! b g r)]
            [(unsafe-fx= a 0) (void)]          ; all zeros already
            [else (put! (times-alpha b) (times-alpha g) (times-alpha r))])
      (loop (unsafe-fx+ i 4))))
  stored)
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
  (check-equal? (format "~a" p) "#<picture 2x2>")
  ;; every colour under every alpha, against the sum it stands for
  (define every (apply bytes (for*/list ([a 256] [v 256] [c (in-list (list v (- 255 v) (quotient v 2) a))]) c)))
  (define (times v a) (quotient (+ (* v a) 127) 255))
  (define stored (picture-stored (pixels->picture 256 256 every)))
  (check-equal? stored (apply bytes (for*/list ([a 256] [v 256] [c (in-list (list (times (quotient v 2) a) (times (- 255 v) a) (times v a) a))]) c)))
  (define as-stored (pixels->picture 256 256 stored #:stored? #t))
  (check-equal? as-stored (pixels->picture 256 256 every))
  (bytes-set! stored 1020 77)
  (check-false (= 77 (bytes-ref (picture-stored as-stored) 1020)) "bytes that may change are copied")
  (define fixed (bytes->immutable-bytes stored))
  (check-eq? (picture-stored (pixels->picture 256 256 fixed #:stored? #t)) fixed)
  (check-exn exn:fail:contract? (lambda () (pixels->picture 2 2 (bytes 1 2 3))))
  ;; pixels that a backend has taken over
  (define elsewhere (pixels->picture 2 2 bs #:scale 2))
  (define larger (picture-at-scale elsewhere 1))
  (define there (picture-stored elsewhere))
  (define reads 0)
  (hold-elsewhere! elsewhere (lambda () (set! reads (add1 reads)) (bytes-copy there)))
  (check-equal? larger (picture-at-scale elsewhere 1))
  (check-equal? reads 0 "one that shares its pixels is equal without them")
  (check-equal? elsewhere p)
  (check-not-equal? elsewhere (pixels->picture 2 2 (make-bytes 16 255) #:scale 2))
  (define asked reads)
  (check-not-equal? (pixels->picture 2 2 (make-bytes 16 255) #:scale 2) elsewhere)
  (check-equal? reads asked "a few bytes tell them apart")
  (check-equal? (equal-hash-code elsewhere) (equal-hash-code p))
  (let-values ([(_w _h back) (picture-pixels larger)]) (check-equal? back bs)))
