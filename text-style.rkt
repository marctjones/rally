#lang racket/base
;; Named text styles (layer 0; design section 11, C2, #148): how a stretch of a longer text looks, as an immutable
;; value with only the attributes it cares about. Several may cover one word, a keyword inside a link inside a search
;; hit; they are merged in order, a later one winning attribute by attribute. A theme gives the names their styles
;; (theme.rkt's #:text-styles), so an extension says 'comment and never a colour.
;;
;;   (text-style #:color 'accent #:weight 'bold)
;;   (merge-text-styles under over)      over's attributes, and under's where over has none
;;   (text-style-font base style)        the font% that style makes of base; the same font% for the same two
;;
;; A colour is a theme role (a symbol) or a colour value. A size is a factor of the text's own size.
(require racket/class racket/contract/base racket/draw "color.rkt")
(define weight/c (or/c #f (integer-in 100 1000) 'thin 'ultralight 'light 'semilight 'book 'normal 'medium 'semibold 'bold 'ultrabold 'heavy 'ultraheavy))
(define slant/c (or/c #f 'normal 'slant 'italic))
(define ink/c (or/c #f symbol? color/c))
(define underline/c (or/c #f 'none 'line 'wavy))
(provide
 (contract-out
  [text-style (->* () (#:color ink/c #:background ink/c #:weight weight/c #:slant slant/c #:underline underline/c
                       #:strike (or/c #f 'none 'line) #:family (or/c #f 'code string?) #:size (or/c #f (>/c 0)))
                   text-style?)]
  [text-style? (-> any/c boolean?)]
  [text-style-color (-> text-style? ink/c)]
  [text-style-background (-> text-style? ink/c)]
  [text-style-weight (-> text-style? weight/c)]
  [text-style-slant (-> text-style? slant/c)]
  [text-style-underline (-> text-style? underline/c)]
  [text-style-strike (-> text-style? (or/c #f 'none 'line))]
  [text-style-family (-> text-style? (or/c #f 'code string?))]
  [text-style-size (-> text-style? (or/c #f (>/c 0)))]
  [plain-text-style text-style?]
  [merge-text-styles (-> text-style? text-style? text-style?)]
  [text-style-font (-> (is-a?/c font%) text-style? (is-a?/c font%))]))

(struct style (color background weight slant underline strike family size) #:transparent #:reflection-name 'text-style)
(define (text-style #:color [color #f] #:background [background #f] #:weight [weight #f] #:slant [slant #f]
                    #:underline [underline #f] #:strike [strike #f] #:family [family #f] #:size [size #f])
  (style color background weight slant underline strike family size))
(define text-style? style?)
(define text-style-color style-color)
(define text-style-background style-background)
(define text-style-weight style-weight)
(define text-style-slant style-slant)
(define text-style-underline style-underline)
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
            (pick style-underline) (pick style-strike) (pick style-family) (pick style-size))]))

;; font% -> (font attributes -> font%): text is measured per font% object, so equal styles share one.
(define fonts (make-weak-hasheq))
(define (text-style-font base s)
  (define key (list (style-weight s) (style-slant s) (style-family s) (style-size s)))
  (if (equal? key '(#f #f #f #f))
      base
      (hash-ref! (hash-ref! fonts base make-hash) key
                 (lambda ()
                   (define family (style-family s))
                   (make-font #:size (* (send base get-size) (or (style-size s) 1))
                              #:size-in-pixels? (send base get-size-in-pixels)
                              #:face (cond [(string? family) family] [family #f] [else (send base get-face)])
                              #:family (if (eq? family 'code) 'modern (send base get-family))
                              #:weight (or (style-weight s) (send base get-weight))
                              #:style (or (style-slant s) (send base get-style))
                              #:smoothing (send base get-smoothing) #:hinting (send base get-hinting))))))

(module+ test
  (require rackunit)
  (test-case "a later style wins where it says something"
    (define s (merge-text-styles (text-style #:color 'accent #:weight 'bold) (text-style #:color "red" #:underline 'line)))
    (check-equal? s (text-style #:color "red" #:weight 'bold #:underline 'line)))
  (test-case "equal styles give the same font, and a style with no font attribute the base itself"
    (define base (make-font #:size 12))
    (check-eq? (text-style-font base (text-style #:color "red")) base)
    (check-eq? (text-style-font base (text-style #:weight 'bold)) (text-style-font base (text-style #:weight 'bold #:color "red")))
    (check-equal? (send (text-style-font base (text-style #:size 1.5)) get-size) 18.0)))
