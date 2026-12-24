#lang racket/base
;; A cell's style (grid-source.rkt, rally #105) as plain data, and back (layer 2; rally #407). The data is an immutable hash with
;; what the style says: the parts of its text-style by their names, 'fill, 'wrap? and 'vertical-align. Colours are strings, or the
;; theme's names. The way back goes through the constructors, so that they say what a style is, whoever made the hash.
(require racket/contract/base "../drawing/color.rkt" "../drawing/text-style.rkt" "grid-source.rkt")
(provide (contract-out [cell-style->data (-> cell-style? (and/c hash? immutable?))]
                       [data->cell-style (-> any/c (or/c #f cell-style?))]))   ; #f for what is no style

(define (ink v) (if (rgba? v) (color->hex v) v))
(define (cell-style->data s)
  (define t (cell-style-text s))
  (for/hasheq ([name (in-list '(color background weight slant underline strike family size fill wrap? vertical-align))]
               [v (in-list (list (ink (text-style-color t)) (ink (text-style-background t)) (text-style-weight t) (text-style-slant t)
                                 (text-style-underline t) (text-style-strike t) (text-style-family t) (text-style-size t)
                                 (ink (cell-style-fill s)) (cell-style-wrap? s) (cell-style-vertical-align s)))]
               #:when v)
    (values name v)))

(define names '(color background weight slant underline strike family size fill wrap? vertical-align))
(define (data->cell-style h)
  (define (ref name) (hash-ref h name #f))
  (define (ink-ok? v) (or (not v) (symbol? v) (and (string? v) (parse-color v) #t)))
  (and (hash? h) (immutable? h) (for/and ([k (in-hash-keys h)]) (memq k names))
       ;; a constructor or parse-color raises for a value that is none
       (with-handlers ([exn:fail:contract? (lambda (_) #f)])
         (define size (ref 'size))
         (and (ink-ok? (ref 'color)) (ink-ok? (ref 'background)) (ink-ok? (ref 'fill))
              (or (not size) (<= 1/4 size 8))
              (cell-style #:text (text-style #:color (ref 'color) #:background (ref 'background) #:weight (ref 'weight) #:slant (ref 'slant)
                                             #:underline (ref 'underline) #:strike (ref 'strike) #:family (ref 'family) #:size size)
                          #:fill (ref 'fill) #:wrap? (ref 'wrap?) #:vertical-align (or (ref 'vertical-align) 'center))))))

(module+ test
  (require rackunit)
  (define s (cell-style #:text (text-style #:color (rgba 255 0 0) #:weight 'bold) #:fill 'match #:wrap? #t))
  (check-equal? (cell-style->data s) (hasheq 'color "#FF0000" 'weight 'bold 'fill 'match 'wrap? #t 'vertical-align 'center))
  (check-equal? (cell-style->data (data->cell-style (cell-style->data s))) (cell-style->data s))
  (for ([bad (list 7 (hasheq 'colour "red") (hasheq 'color "no such colour") (hasheq 'size 1000) (hasheq 'size +nan.0) (hasheq 'fill 3) (hasheq 'wrap? 'yes)
                   (hasheq 'weight 'heavyish) (make-hasheq))])
    (check-false (data->cell-style bad))))
