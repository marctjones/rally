#lang racket/base
;; A cell's style (grid-source.rkt, rally #105) as plain data, and back (layer 2; rally #407). The data is an immutable hash with
;; what the style says: the parts of its text-style by their names, 'fill, 'wrap?, 'vertical-align, 'overflow?, 'border, 'indent, 'whole?
;; and 'mark, a hash of 'text and 'color.
;; Colours are strings, or the theme's names. A border is a hash of 'top, 'right, 'bottom and 'left, each a hash of
;; 'width, 'color and 'kind, or #f. The way back goes through the constructors under contract, so that they say what a style is, whoever made
;; the hash: a description's may come from another program.
(require "../base/contract.rkt" "../drawing/color.rkt" (except-in "../drawing/text-style.rkt" text-style) (only-in (submod "../drawing/text-style.rkt" checked) text-style)
         (except-in "grid-source.rkt" cell-style cell-line cell-border cell-mark)
         (only-in (submod "grid-source.rkt" checked) cell-style cell-line cell-border cell-mark))
(provide (contract-out [cell-style->data (-> cell-style? (and/c hash? immutable?))]
                       [data->cell-style (-> any/c (or/c #f cell-style?))]))   ; #f for what is no style

(define (ink v) (if (rgba? v) (color->hex v) v))
(define (line->data ln)
  (and ln
       (for/hasheq ([name (in-list '(width color kind))]
                    [v (in-list (list (cell-line-width ln) (ink (cell-line-color ln)) (cell-line-kind ln)))]
                    #:when v)
         (values name v))))
(define (border->data b)
  (and b (for/hasheq ([name (in-list '(top right bottom left))]
                      [ln (in-list (list (cell-border-top b) (cell-border-right b) (cell-border-bottom b) (cell-border-left b)))]
                      #:when ln)
           (values name (line->data ln)))))
(define (cell-style->data s)
  (define t (cell-style-text s))
  (define mark (cell-style-mark s))
  (for/hasheq ([name (in-list names)]
               [v (in-list (list (ink (text-style-color t)) (ink (text-style-background t)) (text-style-weight t) (text-style-slant t)
                                 (text-style-underline t) (ink (text-style-underline-color t)) (text-style-strike t) (text-style-family t) (text-style-size t)
                                 (ink (cell-style-fill s)) (cell-style-wrap? s) (cell-style-vertical-align s)
                                 (cell-style-overflow? s) (border->data (cell-style-border s))
                                 (and (positive? (cell-style-indent s)) (cell-style-indent s)) (cell-style-whole? s)
                                 (and mark (let ([text (hasheq 'text (cell-mark-text mark))] [color (ink (cell-mark-color mark))])
                                             (if color (hash-set text 'color color) text)))))]
               #:when v)
    (values name v)))

(define names '(color background weight slant underline underline-color strike family size fill wrap? vertical-align overflow? border indent whole? mark))
(define mark-names '(text color))
(define line-names '(width color kind))
(define border-names '(top right bottom left))
(define (data->line v)
  (cond
    [(not v) #f]
    [(and (hash? v) (immutable? v) (for/and ([k (in-hash-keys v)]) (memq k line-names)))
     (define width (hash-ref v 'width #f))
     (define color (hash-ref v 'color #f))
     (define kind (hash-ref v 'kind 'solid))
     (and (or (not width) (and (real? width) (positive? width)))
          (or (not color) (symbol? color) (and (string? color) (parse-color color) #t))
          (memq kind '(solid double dashed dotted))
          (cell-line #:width width #:color color #:kind kind))]
    [else #f]))
(define (data->border v)
  (cond
    [(not v) #f]
    [(and (hash? v) (immutable? v) (for/and ([k (in-hash-keys v)]) (memq k border-names)))
     (define top (data->line (hash-ref v 'top #f)))
     (define right (data->line (hash-ref v 'right #f)))
     (define bottom (data->line (hash-ref v 'bottom #f)))
     (define left (data->line (hash-ref v 'left #f)))
     (and (or (not (hash-ref v 'top #f)) top) (or (not (hash-ref v 'right #f)) right)
          (or (not (hash-ref v 'bottom #f)) bottom) (or (not (hash-ref v 'left #f)) left)
          (cell-border #:top top #:right right #:bottom bottom #:left left))]
    [else #f]))
(define (data->mark v)
  (and (hash? v) (immutable? v) (for/and ([k (in-hash-keys v)]) (memq k mark-names))
       (let ([text (hash-ref v 'text #f)] [color (hash-ref v 'color #f)])
         (and (string? text) (or (not color) (symbol? color) (and (string? color) (parse-color color) #t)) (cell-mark text #:color color)))))
(define (data->cell-style h)
  (define (ref name) (hash-ref h name #f))
  (define (ink-ok? v) (or (not v) (symbol? v) (and (string? v) (parse-color v) #t)))
  (and (hash? h) (immutable? h) (for/and ([k (in-hash-keys h)]) (memq k names))
       ;; a constructor or parse-color raises for a value that is none
       (with-handlers ([exn:fail:contract? (lambda (_) #f)])
         (define size (ref 'size))
         (define overflow? (ref 'overflow?))
         (define border (data->border (ref 'border)))
         (define mark (data->mark (ref 'mark)))
         (and (ink-ok? (ref 'color)) (ink-ok? (ref 'background)) (ink-ok? (ref 'fill)) (ink-ok? (ref 'underline-color))
              (or (not size) (<= 1/4 size 8))
              (or (not overflow?) (eq? overflow? #t))
              (or (not (ref 'border)) border)
              (or (not (ref 'mark)) mark)
              (cell-style #:text (text-style #:color (ref 'color) #:background (ref 'background) #:weight (ref 'weight) #:slant (ref 'slant)
                                             #:underline (ref 'underline) #:underline-color (ref 'underline-color) #:strike (ref 'strike) #:family (ref 'family) #:size size)
                          #:fill (ref 'fill) #:wrap? (ref 'wrap?) #:vertical-align (or (ref 'vertical-align) 'center)
                          #:overflow? (and overflow? #t) #:border border
                          #:indent (or (ref 'indent) 0) #:whole? (ref 'whole?) #:mark mark)))))

(module+ test
  (require rackunit)
  (define s (cell-style #:text (text-style #:color (rgba 255 0 0) #:weight 'bold) #:fill 'match #:wrap? #t))
  (check-equal? (cell-style->data s) (hasheq 'color "#FF0000" 'weight 'bold 'fill 'match 'wrap? #t 'vertical-align 'center))
  (check-equal? (cell-style->data (data->cell-style (cell-style->data s))) (cell-style->data s))
  (for ([bad (list 7 (hasheq 'colour "red") (hasheq 'color "no such colour") (hasheq 'size 1000) (hasheq 'size +nan.0) (hasheq 'fill 3) (hasheq 'wrap? 'yes)
                   (hasheq 'weight 'heavyish) (make-hasheq))])
    (check-false (data->cell-style bad))))
