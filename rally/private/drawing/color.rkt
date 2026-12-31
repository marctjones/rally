#lang racket/base
;; Colours (layer 0; design §10): the value every colour of Rally's is, parsing "#RRGGBB" and "#AARRGGBB", compositing a
;; translucent token onto the ground it sits on, HSL shades for an accent ramp, and WCAG contrast. Pure.
;;
;;   (rgba r g b [a])         a colour: red, green and blue from 0 to 255, and how much it covers, 0 to 1
;;   (parse-color v)          v: "#RRGGBB", "#AARRGGBB" (XAML's order), an rgba or a colour name -> an rgba
;;   (color->hex c)           "#RRGGBB", or "#AARRGGBB" when c is translucent
;;   (color-word c)           #xAARRGGBB, as a flonum
;;   (color-over fg bg)             fg composited onto bg (both colours), an opaque rgba
;;   (color-shade c dl)             c with its HSL lightness moved by dl (-1..1), as Avalonia and WinUI
;;                            derive an accent's light and dark shades
;;   (color-with-alpha c a)   c, covering as much as a says
;;   (relative-luminance c)   WCAG 2.x relative luminance, 0..1
;;   (contrast-ratio a b)     WCAG 2.x contrast ratio, 1..21, of two opaque colours
(require (only-in racket/flonum ->fl) racket/math racket/string "../base/contract.rkt")
(provide
 (contract-out
  [rgba (->* (byte? byte? byte?) ((real-in 0 1)) rgba?)]
  [rgba? (-> any/c boolean?)]
  [rgba-red (-> rgba? byte?)]
  [rgba-green (-> rgba? byte?)]
  [rgba-blue (-> rgba? byte?)]
  [rgba-alpha (-> rgba? (real-in 0 1))]
  [color/c flat-contract?]
  [color-string? (-> any/c boolean?)]
  [parse-color (-> color/c rgba?)]
  [color-word (-> color/c flonum?)]
  [color->hex (-> color/c string?)]
  [color-over (-> color/c color/c rgba?)]
  [color-shade (-> color/c real? rgba?)]
  [color-with-alpha (-> color/c (real-in 0 1) rgba?)]
  [relative-luminance (-> color/c (real-in 0 1))]
  [contrast-ratio (-> color/c color/c (>=/c 1))]))

;; The alpha is always inexact, so two colours that say the same are equal.
(struct rgba (red green blue alpha) #:transparent #:constructor-name make-rgba #:omit-define-syntaxes)
(define (rgba r g b [a 1.0]) (make-rgba r g b (exact->inexact a)))

;; A colour as a caller may give it: "#RRGGBB", "#AARRGGBB", a colour's name, or an rgba. parse-color
;; says which strings are colours.
(define color/c (or/c string? rgba?))

(define (from-number n a) (rgba (arithmetic-shift n -16) (bitwise-and (arithmetic-shift n -8) 255) (bitwise-and n 255) a))
;; The colour a string says, or #f. Every drawing of a colour asks, thousands of times a frame in a table: so digit by digit, and a name as
;; it is before it is made plain.
(define (string->color s)
  (define n (string-length s))
  (cond
    [(and (or (= n 7) (= n 9)) (char=? #\# (string-ref s 0)))
     (define v (for/fold ([v 0]) ([c (in-string s 1)]) (define d (hex-digit c)) (and v d (+ (* 16 v) d))))
     (and v (from-number (bitwise-and v #xFFFFFF) (if (= n 9) (/ (arithmetic-shift v -24) 255.0) 1.0)))]
    [(or (hash-ref color-names s #f) (hash-ref color-names (string-replace (string-foldcase s) " " "") #f)) => (lambda (n) (from-number n 1.0))]
    [else #f]))
(define (hex-digit c)
  (cond [(char<=? #\0 c #\9) (- (char->integer c) 48)]
        [(char<=? #\a c #\f) (- (char->integer c) 87)]
        [(char<=? #\A c #\F) (- (char->integer c) 55)]
        [else #f]))
(define (color-string? v) (and (string? v) (string->color v) #t))
(define (parse-color v)
  (cond
    [(rgba? v) v]
    [(string->color v)]
    [else (raise-argument-error 'parse-color "a colour: \"#RRGGBB\", \"#AARRGGBB\", an rgba or a colour name" v)]))

;; The names a colour may be given by, in any case and with or without spaces ("Light Gray"), and what they stand for:
;; those of racket/draw's the-color-database, whose values Rally's programs have been drawn with. Some are not CSS's
;; ("green" is #00FF00).
(define color-names
  (hash "aliceblue" #xF0F8FF "antiquewhite" #xFAEBD7 "aqua" #x00FFFF "aquamarine" #x70D890 "azure" #xF0FFFF
        "beige" #xF5F5DC "bisque" #xFFE4C4 "black" #x000000 "blanchedalmond" #xFFEBCD "blue" #x0000FF
        "blueviolet" #x8A2BE2 "brown" #x843C24 "burlywood" #xDEB887 "cadetblue" #x5F9EA0 "chartreuse" #x7FFF00
        "chocolate" #xD2691E "coral" #xFF7F50 "cornflowerblue" #x6495ED "cornsilk" #xFFF8DC "crimson" #xDC143C
        "cyan" #x00FFFF "darkblue" #x00008B "darkcyan" #x008B8B "darkgoldenrod" #xB8860B "darkgray" #xA9A9A9
        "darkgreen" #x006400 "darkkhaki" #xBDB76B "darkmagenta" #x8B008B "darkolivegreen" #x556B2F
        "darkorange" #xFF8C00 "darkorchid" #x9932CC "darkred" #x8B0000 "darksalmon" #xE9967A "darkseagreen" #x8FBC8B
        "darkslateblue" #x483D8B "darkslategray" #x2F4F4F "darkturquoise" #x00CED1 "darkviolet" #x9400D3
        "deeppink" #xFF1493 "deepskyblue" #x00BFFF "dimgray" #x696969 "dodgerblue" #x1E90FF "firebrick" #xB22222
        "floralwhite" #xFFFAF0 "forestgreen" #x228B22 "fuchsia" #xFF00FF "gainsboro" #xDCDCDC "ghostwhite" #xF8F8FF
        "gold" #xFFD700 "goldenrod" #xDAA520 "gray" #xBEBEBE "green" #x00FF00 "greenyellow" #xADFF2F
        "honeydew" #xF0FFF0 "hotpink" #xFF69B4 "indianred" #xCD5C5C "indigo" #x4B0082 "ivory" #xFFFFF0
        "khaki" #xF0E68C "lavender" #xE6E6FA "lavenderblush" #xFFF0F5 "lawngreen" #x7CFC00 "lemonchiffon" #xFFFACD
        "lightblue" #xADD8E6 "lightcoral" #xF08080 "lightcyan" #xE0FFFF "lightgoldenrodyellow" #xFAFAD2
        "lightgray" #xD3D3D3 "lightgreen" #x90EE90 "lightpink" #xFFB6C1 "lightsalmon" #xFFA07A
        "lightseagreen" #x20B2AA "lightskyblue" #x87CEFA "lightslategray" #x778899 "lightsteelblue" #xB0C4DE
        "lightyellow" #xFFFFE0 "lime" #x00FF00 "limegreen" #x32CD32 "linen" #xFAF0E6 "magenta" #xFF00FF
        "maroon" #xB03060 "mediumaquamarine" #x66CDAA "mediumblue" #x0000CD "mediumforestgreen" #x6B8E23
        "mediumgoldenrod" #xEAEAAD "mediumorchid" #xBA55D3 "mediumpurple" #x9370DB "mediumseagreen" #x3CB371
        "mediumslateblue" #x7B68EE "mediumspringgreen" #x00FA9A "mediumturquoise" #x48D1CC
        "mediumvioletred" #xC71585 "midnightblue" #x191970 "mintcream" #xF5FFFA "mistyrose" #xFFE4E1
        "moccasin" #xFFE4B5 "navajowhite" #xFFDEAD "navy" #x24248C "oldlace" #xFDF5E6 "olive" #x808000
        "olivedrab" #x6B8E23 "orange" #xFFA500 "orangered" #xFF4500 "orchid" #xDA70D6 "palegoldenrod" #xEEE8AA
        "palegreen" #x98FB98 "paleturquoise" #xAFEEEE "palevioletred" #xDB7093 "papayawhip" #xFFEFD5
        "peachpuff" #xFFDAB9 "peru" #xCD853F "pink" #xFFC0CB "plum" #xDDA0DD "powderblue" #xB0E0E6 "purple" #xA020F0
        "red" #xFF0000 "rosybrown" #xBC8F8F "royalblue" #x4169E1 "saddlebrown" #x8B4513 "salmon" #xFA8072
        "sandybrown" #xF4A460 "seagreen" #x2E8B57 "seashell" #xFFF5EE "sienna" #xA0522D "silver" #xC0C0C0
        "skyblue" #x87CEEB "slateblue" #x6A5ACD "slategray" #x708090 "snow" #xFFFAFA "springgreen" #x00FF7F
        "steelblue" #x4682B4 "tan" #xD2B48C "teal" #x008080 "thistle" #xD8BFD8 "tomato" #xFF6347
        "turquoise" #x40E0D0 "violet" #xEE82EE "violetred" #xD02090 "wheat" #xF5DEB3 "white" #xFFFFFF
        "whitesmoke" #xF5F5F5 "yellow" #xFFFF00 "yellowgreen" #x9ACD32))

;; A colour as a display list has it where there are many: 0xAARRGGBB, as a flonum
(define (color-word color)
  (define c (parse-color color))
  (define alpha (rgba-alpha c))
  (->fl (+ (* 16777216 (if (eqv? alpha 1.0) 255 (exact-round (* 255 alpha)))) (* 65536 (rgba-red c)) (* 256 (rgba-green c)) (rgba-blue c))))

(define (h2 n) (string-upcase (if (< n 16) (format "0~x" n) (format "~x" n))))
(define (color->hex c0)
  (define c (parse-color c0))
  (define a (exact-round (* 255 (rgba-alpha c))))
  (string-append "#" (if (= a 255) "" (h2 a)) (h2 (rgba-red c)) (h2 (rgba-green c)) (h2 (rgba-blue c))))

(define (color-over fg0 bg0)
  (define fg (parse-color fg0)) (define bg (parse-color bg0))
  (define a (rgba-alpha fg))
  (define (mix f b) (exact-round (+ (* a f) (* (- 1 a) b))))
  (rgba (mix (rgba-red fg) (rgba-red bg)) (mix (rgba-green fg) (rgba-green bg))
               (mix (rgba-blue fg) (rgba-blue bg)) 1.0))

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
  (define-values (h s l) (rgb->hsl (/ (rgba-red c) 255.0) (/ (rgba-green c) 255.0) (/ (rgba-blue c) 255.0)))
  (define-values (r g b) (hsl->rgb h s (max 0.0 (min 1.0 (+ l dl)))))
  (rgba (exact-round (* 255 r)) (exact-round (* 255 g)) (exact-round (* 255 b)) (rgba-alpha c)))

;; c, covering as much as alpha says.
(define (color-with-alpha c0 alpha)
  (define c (parse-color c0))
  (rgba (rgba-red c) (rgba-green c) (rgba-blue c) alpha))

;; ---- WCAG contrast ----------------------------------------------------------------------------------

(define (relative-luminance c0)
  (define c (parse-color c0))
  (define (lin v0)
    (define v (/ v0 255.0))
    (if (<= v 0.04045) (/ v 12.92) (expt (/ (+ v 0.055) 1.055) 2.4)))
  (+ (* 0.2126 (lin (rgba-red c))) (* 0.7152 (lin (rgba-green c))) (* 0.0722 (lin (rgba-blue c)))))

(define (contrast-ratio a b)
  (define la (relative-luminance a)) (define lb (relative-luminance b))
  (/ (+ (max la lb) 0.05) (+ (min la lb) 0.05)))
