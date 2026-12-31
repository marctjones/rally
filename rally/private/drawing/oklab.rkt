#lang racket/base
;; Colours mixed as they look (layer 0; docs/DESIGN.md §6 "Paints, shadows and opacity"): in Oklab, a space where halfway between two
;; colours looks halfway. https://bottosson.github.io/posts/oklab/ has the numbers. Pure.
;;
;;   (oklab-between a b t)    the colour so far from a to b, two rgbas
;;   (oklab-stops stops)      a gradient's stops with more between them, so that mixing those plainly comes to the same. All that draws
;;                            mixes plainly, a PDF and a printer too, so a gradient is the same on each
(require racket/flonum racket/list racket/math "../base/contract.rkt" "color.rkt")
(define stops/c (listof (cons/c (real-in 0 1) rgba?)))
(provide
 (contract-out
  [oklab-between (-> rgba? rgba? (real-in 0 1) rgba?)]
  [oklab-stops (-> stops/c stops/c)]))

(define (oklab-between a b t)
  (between a b (oklab a) (oklab b) (real->double-flonum t)))
(define (between a b la lb t)
  (define (mix x y) (fl+ x (fl* t (fl- y x))))
  (define-values (r g b*) (apply linear (map mix la lb)))
  (rgba (encoded r) (encoded g) (encoded b*) (max 0.0 (min 1.0 (mix (rgba-alpha a) (rgba-alpha b))))))

;; how many steps two stops are apart: the most that plain mixing is off between them is then under one of 255
(define steps 16)
(define (oklab-stops stops)
  (append
   (append*
    (for/list ([s (in-list stops)] [next (in-list (cdr stops))])
      (define-values (p a q b) (values (car s) (cdr s) (car next) (cdr next)))
      (cond [(or (= p q) (equal? a b)) (list s)]
            [else
             (define-values (la lb) (values (oklab a) (oklab b)))
             (cons s (for/list ([i (in-range 1 steps)])
                       (define t (fl/ (->fl i) (->fl steps)))
                       (cons (+ p (* t (- q p))) (between a b la lb t))))])))
   (list (last stops))))

;; ---- there and back ------------------------------------------------------------------------------------------

(define (root v) (flexpt v (fl/ 1.0 3.0)))
(define (oklab c)
  (define (light v) (let ([v (fl/ (->fl v) 255.0)]) (if (fl<= v 0.04045) (fl/ v 12.92) (flexpt (fl/ (fl+ v 0.055) 1.055) 2.4))))
  (define-values (r g b) (values (light (rgba-red c)) (light (rgba-green c)) (light (rgba-blue c))))
  (define (sum x y z a b c) (fl+ (fl+ (fl* x a) (fl* y b)) (fl* z c)))
  (define l (root (sum 0.4122214708 0.5363325363 0.0514459929 r g b)))
  (define m (root (sum 0.2119034982 0.6806995451 0.1073969566 r g b)))
  (define s (root (sum 0.0883024619 0.2817188376 0.6299787005 r g b)))
  (list (sum 0.2104542553 0.7936177850 -0.0040720468 l m s)
        (sum 1.9779984951 -2.4285922050 0.4505937099 l m s)
        (sum 0.0259040371 0.7827717662 -0.8086757660 l m s)))
(define (linear L A B)
  (define (cube x y) (let ([v (fl+ L (fl+ (fl* x A) (fl* y B)))]) (fl* v (fl* v v))))
  (define-values (l m s) (values (cube 0.3963377774 0.2158037573) (cube -0.1055613458 -0.0638541728) (cube -0.0894841775 -1.2914855480)))
  (values (fl+ (fl+ (fl* 4.0767416621 l) (fl* -3.3077115913 m)) (fl* 0.2309699292 s))
          (fl+ (fl+ (fl* -1.2684380046 l) (fl* 2.6097574011 m)) (fl* -0.3413193965 s))
          (fl+ (fl+ (fl* -0.0041960863 l) (fl* -0.7034186147 m)) (fl* 1.7076147010 s))))
(define (encoded v)
  (define e (if (fl<= v 0.0031308) (fl* 12.92 v) (fl- (fl* 1.055 (flexpt v (fl/ 1.0 2.4))) 0.055)))
  (max 0 (min 255 (exact-round (fl* 255.0 e)))))
