#lang racket/base
;; Named text styles (layer 0; design section 11, C2, #148): how a stretch of a longer text looks, as an immutable
;; value with only the attributes it cares about. Several may cover one word, a keyword inside a link inside a search
;; hit; they are merged in order, a later one winning attribute by attribute. A theme gives the names their styles
;; (theme.rkt's #:text-styles), so an extension says 'comment and never a colour.
;;
;;   (text-style #:color 'accent #:weight 'bold)
;;   (merge-text-styles under over)      over's attributes, and under's where over has none
;;   (text-style-font base style)        the font that style makes of base
;;
;; A colour is a theme role (a symbol) or a colour value. underline-color: that of the line under the text, when it is not the text's. A size is a factor of the text's own size.
(require "../base/contract.rkt" "color.rkt" (rename-in "font.rkt" [weight/c font-weight/c] [slant/c font-slant/c]))
(define weight/c (or/c #f font-weight/c))
(define slant/c (or/c #f font-slant/c))
(define ink/c (or/c #f symbol? color/c))
(define underline/c (or/c #f 'none 'line 'wavy 'dotted))
(provide
 (contract-out
  [text-style (->* () (#:color ink/c #:background ink/c #:weight weight/c #:slant slant/c #:underline underline/c #:underline-color ink/c
                       #:strike (or/c #f 'none 'line) #:family (or/c #f 'code string?) #:size (or/c #f (>/c 0)))
                   text-style?)]
  [text-style? (-> any/c boolean?)]
  [text-style-color (-> text-style? ink/c)]
  [text-style-background (-> text-style? ink/c)]
  [text-style-weight (-> text-style? weight/c)]
  [text-style-slant (-> text-style? slant/c)]
  [text-style-underline (-> text-style? underline/c)]
  [text-style-underline-color (-> text-style? ink/c)]
  [text-style-strike (-> text-style? (or/c #f 'none 'line))]
  [text-style-family (-> text-style? (or/c #f 'code string?))]
  [text-style-size (-> text-style? (or/c #f (>/c 0)))]
  [plain-text-style text-style?]
  [merge-text-styles (-> text-style? text-style? text-style?)]
  [text-style-sayings (listof (-> text-style? any/c))]
  [text-style-font (-> font? text-style? font?)]))

(struct style (color background weight slant underline underline-color strike family size) #:transparent #:reflection-name 'text-style)
(define (text-style #:color [color #f] #:background [background #f] #:weight [weight #f] #:slant [slant #f]
                    #:underline [underline #f] #:underline-color [underline-color #f] #:strike [strike #f] #:family [family #f] #:size [size #f])
  (style color background weight slant underline underline-color strike family size))
(define text-style? style?)
(define text-style-color style-color)
(define text-style-background style-background)
(define text-style-weight style-weight)
(define text-style-slant style-slant)
(define text-style-underline style-underline)
(define text-style-underline-color style-underline-color)
(define text-style-strike style-strike)
(define text-style-family style-family)
(define text-style-size style-size)
(define plain-text-style (text-style))

(define (merge-text-styles under over)
  (cond
    [(eq? under plain-text-style) over]
    [(eq? over plain-text-style) under]
    [else
     (define-syntax-rule (pick get) (or (get over) (get under)))
     (style (pick style-color) (pick style-background) (pick style-weight) (pick style-slant)
            (pick style-underline)
            ;; the colour goes with the line: another line has its own, or the text's
            (if (style-underline over) (style-underline-color over) (pick style-underline-color))
            (pick style-strike) (pick style-family) (pick style-size))]))

;; Whether a style says a thing, for each that it can say. In a merge of many, the last that says it is the only one that counts for it.
(define text-style-sayings
  (list style-color style-background style-weight style-slant style-underline (lambda (s) (or (style-underline s) (style-underline-color s))) style-strike style-family style-size))

(define (text-style-font base s)
  (define family (style-family s))
  (if (or (style-weight s) (style-slant s) family (style-size s))
      (font-with base
                 #:family (cond [(eq? family 'code) 'monospace] [else (or family (font-families base))])
                 #:size (* (font-size base) (or (style-size s) 1))
                 #:weight (or (style-weight s) (font-weight base))
                 #:slant (or (style-slant s) (font-slant base)))
      base))

(module+ test
  (require rackunit)
  (test-case "a later style wins where it says something"
    (define s (merge-text-styles (text-style #:color 'accent #:weight 'bold) (text-style #:color "red" #:underline 'line)))
    (check-equal? s (text-style #:color "red" #:weight 'bold #:underline 'line)))
  (test-case "a line's colour goes with the line"
    (define wave (text-style #:underline 'wavy #:underline-color 'error))
    (check-equal? (merge-text-styles (text-style #:color 'accent #:underline 'line) wave) (text-style #:color 'accent #:underline 'wavy #:underline-color 'error))
    (check-equal? (merge-text-styles wave (text-style #:underline 'line)) (text-style #:underline 'line))
    (check-equal? (merge-text-styles wave (text-style #:underline-color "red")) (text-style #:underline 'wavy #:underline-color "red")))
  (test-case "a style changes what it says of a font, and one with no font attribute nothing"
    (define base (font #:family "Inter" #:size 12))
    (check-eq? (text-style-font base (text-style #:color "red")) base)
    (check-equal? (text-style-font base (text-style #:weight 'bold #:color "red")) (font #:family "Inter" #:size 12 #:weight 700))
    (check-equal? (text-style-font base (text-style #:family 'code #:size 1.5)) (font #:family 'monospace #:size 18))))
