#lang racket/base
;; A cell's style (grid-source.rkt, rally #105) as plain data, and back (layer 2; rally #407). The data is an immutable hash with
;; what the style says: the parts of its text-style by their names, 'fill, 'wrap?, 'vertical-align and 'border. A border is a hash with
;; 'top, 'right, 'bottom and 'left, those there are, each a hash of a line's 'width, 'color and 'kind. Colours are strings, or the
;; theme's names. The way back goes through the constructors, so that they say what a style is, whoever made the hash.
(require racket/contract/base "../drawing/color.rkt" "../drawing/text-style.rkt" "grid-source.rkt")
(provide (contract-out [cell-style->data (-> cell-style? (and/c hash? immutable?))]
                       [data->cell-style (-> any/c (or/c #f cell-style?))]))   ; #f for what is no style

(define (ink v) (if (rgba? v) (color->hex v) v))
(define (cell-style->data s)
  (define t (cell-style-text s))
  (for/hasheq ([name (in-list '(color background weight slant underline strike family size fill wrap? vertical-align border))]
               [v (in-list (list (ink (text-style-color t)) (ink (text-style-background t)) (text-style-weight t) (text-style-slant t)
                                 (text-style-underline t) (text-style-strike t) (text-style-family t) (text-style-size t)
                                 (ink (cell-style-fill s)) (cell-style-wrap? s) (cell-style-vertical-align s)
                                 (let ([b (cell-style-border s)]) (and b (border->data b)))))]
               #:when v)
    (values name v)))
(define sides '(top right bottom left))
(define (border->data b)
  (for/hasheq ([side (in-list sides)] [line (in-list (list (cell-border-top b) (cell-border-right b) (cell-border-bottom b) (cell-border-left b)))] #:when line)
    (values side (for/hasheq ([name (in-list '(width color kind))] [v (in-list (list (cell-line-width line) (ink (cell-line-color line)) (cell-line-kind line)))] #:when v)
                   (values name v)))))

(define names '(color background weight slant underline strike family size fill wrap? vertical-align border))
(define (data->cell-style h)
  (define (ref name) (hash-ref h name #f))
  ;; whether v is a hash with no other names than these
  (define (named? v names) (and (hash? v) (immutable? v) (for/and ([k (in-hash-keys v)]) (memq k names))))
  (define (line-ok? v) (or (not v) (and (named? v '(width color kind)) (ink-ok? (hash-ref v 'color #f)))))
  (define (border-ok? v) (or (not v) (and (named? v sides) (andmap line-ok? (hash-values v)))))
  (define (side border name)
    (define v (hash-ref border name #f))
    (and v (cell-line #:width (hash-ref v 'width 1) #:color (hash-ref v 'color #f) #:kind (hash-ref v 'kind 'solid))))
  (define (ink-ok? v) (or (not v) (symbol? v) (and (string? v) (parse-color v) #t)))
  (and (named? h names)
       ;; a constructor or parse-color raises for a value that is none
       (with-handlers ([exn:fail:contract? (lambda (_) #f)])
         (define size (ref 'size))
         (and (ink-ok? (ref 'color)) (ink-ok? (ref 'background)) (ink-ok? (ref 'fill))
              (or (not size) (<= 1/4 size 8)) (border-ok? (ref 'border))
              (cell-style #:text (text-style #:color (ref 'color) #:background (ref 'background) #:weight (ref 'weight) #:slant (ref 'slant)
                                             #:underline (ref 'underline) #:strike (ref 'strike) #:family (ref 'family) #:size size)
                          #:fill (ref 'fill) #:wrap? (ref 'wrap?) #:vertical-align (or (ref 'vertical-align) 'center)
                          #:border (let ([b (ref 'border)])
                                     (and b (cell-border #:top (side b 'top) #:right (side b 'right) #:bottom (side b 'bottom) #:left (side b 'left)))))))))

(module+ test
  (require rackunit)
  (define s (cell-style #:text (text-style #:color (rgba 255 0 0) #:weight 'bold) #:fill 'match #:wrap? #t))
  (check-equal? (cell-style->data s) (hasheq 'color "#FF0000" 'weight 'bold 'fill 'match 'wrap? #t 'vertical-align 'center))
  (check-equal? (cell-style->data (data->cell-style (cell-style->data s))) (cell-style->data s))
  (define lined (cell-style #:border (cell-border #:bottom (cell-line #:kind 'double) #:left (cell-line #:width 2 #:color (rgba 0 0 255)))))
  (check-equal? (cell-style->data lined)
                (hasheq 'vertical-align 'center 'border (hasheq 'bottom (hasheq 'width 1 'kind 'double) 'left (hasheq 'width 2 'color "#0000FF" 'kind 'solid))))
  (check-equal? (cell-style->data (data->cell-style (cell-style->data lined))) (cell-style->data lined))
  (check-equal? (data->cell-style (hasheq 'border (hasheq 'top (hasheq)))) (cell-style #:border (cell-border #:top (cell-line))))
  (for ([border (list 1 (hasheq 'above (hasheq)) (hasheq 'top 1) (hasheq 'top (hasheq 'width 0)) (hasheq 'top (hasheq 'width 100)) (hasheq 'top (hasheq 'kind 'wavy))
                      (hasheq 'top (hasheq 'color "no such colour")) (hasheq 'top (hasheq 'style 'solid)))])
    (check-false (data->cell-style (hasheq 'border border))))
  (for ([bad (list 7 (hasheq 'colour "red") (hasheq 'color "no such colour") (hasheq 'size 1000) (hasheq 'size +nan.0) (hasheq 'fill 3) (hasheq 'wrap? 'yes)
                   (hasheq 'weight 'heavyish) (make-hasheq))])
    (check-false (data->cell-style bad))))
