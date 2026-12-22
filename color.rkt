#lang racket/base
;; Colours as numbers (layer 0; design §10): parsing "#RRGGBB" and "#AARRGGBB", compositing a
;; translucent token onto the ground it sits on, HSL shades for an accent ramp, and WCAG contrast.
;; Pure, racket/draw only (a color% is the value controls draw with).
;;
;;   (parse-color v)          v: "#RRGGBB", "#AARRGGBB" (XAML's order), a color% or a colour name
;;                            -> a color% (alpha kept)
;;   (color->hex c)           "#RRGGBB", or "#AARRGGBB" when c is translucent
;;   (color-over fg bg)             fg composited onto bg (both colours), an opaque color%
;;   (color-shade c dl)             c with its HSL lightness moved by dl (-1..1), as Avalonia and WinUI
;;                            derive an accent's light and dark shades
;;   (relative-luminance c)   WCAG 2.x relative luminance, 0..1
;;   (contrast-ratio a b)     WCAG 2.x contrast ratio, 1..21, of two opaque colours
(require racket/class racket/draw racket/math racket/contract/base)
(provide
 (contract-out
  [color/c flat-contract?]
  [parse-color (-> color/c (is-a?/c color%))]
  [color->hex (-> color/c string?)]
  [color-over (-> color/c color/c (is-a?/c color%))]
  [color-shade (-> color/c real? (is-a?/c color%))]
  [relative-luminance (-> color/c (real-in 0 1))]
  [contrast-ratio (-> color/c color/c (>=/c 1))]))

;; A colour as a caller may give it: "#RRGGBB", "#AARRGGBB", a colour's name, or a color%. parse-color
;; says which strings are colours.
(define color/c (or/c string? (is-a?/c color%)))

(define (parse-color v)
  (cond
    [(is-a? v color%) v]
    [(and (string? v) (regexp-match #px"^#([0-9A-Fa-f]{2})?([0-9A-Fa-f]{6})$" v))
     => (lambda (m)
          (define n (string->number (caddr m) 16))
          (define a (if (cadr m) (/ (string->number (cadr m) 16) 255.0) 1.0))
          (make-object color% (arithmetic-shift n -16) (bitwise-and (arithmetic-shift n -8) 255)
                       (bitwise-and n 255) a))]
    [(string? v)
     (or (send the-color-database find-color v)
         (raise-argument-error 'parse-color "a colour: \"#RRGGBB\", \"#AARRGGBB\" or a colour name" v))]
    [else (raise-argument-error 'parse-color "a colour: \"#RRGGBB\", \"#AARRGGBB\", a color% or a name" v)]))

(define (h2 n) (string-upcase (if (< n 16) (format "0~x" n) (format "~x" n))))
(define (color->hex c0)
  (define c (parse-color c0))
  (define a (exact-round (* 255 (send c alpha))))
  (string-append "#" (if (= a 255) "" (h2 a)) (h2 (send c red)) (h2 (send c green)) (h2 (send c blue))))

(define (color-over fg0 bg0)
  (define fg (parse-color fg0)) (define bg (parse-color bg0))
  (define a (send fg alpha))
  (define (mix f b) (exact-round (+ (* a f) (* (- 1 a) b))))
  (make-object color% (mix (send fg red) (send bg red)) (mix (send fg green) (send bg green))
               (mix (send fg blue) (send bg blue)) 1.0))

;; ---- HSL ------------------------------------------------------------------------------------------

(define (rgb->hsl r g b)
  (define mx (max r g b)) (define mn (min r g b))
  (define l (/ (+ mx mn) 2))
  (cond
    [(= mx mn) (values 0.0 0.0 l)]
    [else
     (define d (- mx mn))
     (define s (if (> l 0.5) (/ d (- 2 mx mn)) (/ d (+ mx mn))))
     (define h (cond [(= mx r) (+ (/ (- g b) d) (if (< g b) 6 0))]
                     [(= mx g) (+ (/ (- b r) d) 2)]
                     [else (+ (/ (- r g) d) 4)]))
     (values (/ h 6) s l)]))

(define (hsl->rgb h s l)
  (cond
    [(zero? s) (values l l l)]
    [else
     (define q (if (< l 0.5) (* l (+ 1 s)) (- (+ l s) (* l s))))
     (define p (- (* 2 l) q))
     (define (hue t0)
       (define t (cond [(< t0 0) (+ t0 1)] [(> t0 1) (- t0 1)] [else t0]))
       (cond [(< t 1/6) (+ p (* (- q p) 6 t))]
             [(< t 1/2) q]
             [(< t 2/3) (+ p (* (- q p) (- 2/3 t) 6))]
             [else p]))
     (values (hue (+ h 1/3)) (hue h) (hue (- h 1/3)))]))

(define (color-shade c0 dl)
  (define c (parse-color c0))
  (define-values (h s l) (rgb->hsl (/ (send c red) 255.0) (/ (send c green) 255.0) (/ (send c blue) 255.0)))
  (define-values (r g b) (hsl->rgb h s (max 0.0 (min 1.0 (+ l dl)))))
  (make-object color% (exact-round (* 255 r)) (exact-round (* 255 g)) (exact-round (* 255 b)) (send c alpha)))

;; ---- WCAG contrast ----------------------------------------------------------------------------------

(define (relative-luminance c0)
  (define c (parse-color c0))
  (define (lin v0)
    (define v (/ v0 255.0))
    (if (<= v 0.04045) (/ v 12.92) (expt (/ (+ v 0.055) 1.055) 2.4)))
  (+ (* 0.2126 (lin (send c red))) (* 0.7152 (lin (send c green))) (* 0.0722 (lin (send c blue)))))

(define (contrast-ratio a b)
  (define la (relative-luminance a)) (define lb (relative-luminance b))
  (/ (+ (max la lb) 0.05) (+ (min la lb) 0.05)))
