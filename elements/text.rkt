#lang racket/base
;; text (layer 4; primitive): measures and draws one run of text. Its name in the API is `label`.
;;
;;   (text "Name" #:style-class 'caption)
;;   (text "OK" #:look-from 'parent)      in a button: the button's font and colour, by state
;;
;; A primitive because nothing else measures and draws text. The pointer goes through a label to
;; what is under it, unless the label has a tooltip or a context menu of its own.
;;
;; With #:wrap? #t it goes over as many lines as its width needs, keeping the line breaks it has
;; (rally #217); lines that do not fit in its height are not drawn.
(require racket/contract/base racket/math "../geom.rkt" (only-in "../gfx.rkt" gfx?) "../private/element.rkt" "../semantics.rkt"
         (only-in "../look.rkt" text-size) "../text-layout.rkt" (only-in "../pango-text.rkt" current-text-shaper)
         "../controls/base.rkt")
(provide text text-type
         (contract-out [text? (-> any/c boolean?)]
                       [draw-text* (->* (gfx? real? real? string? (and/c hash? immutable?)) (#:direction (or/c 'ltr 'rtl)) any)]))

;; At the start edge: the left, or the right where the direction is right to left (#200).
(define (draw-text* g w h s look #:direction [direction 'ltr])
  (draw-text-in g s 0 0 w h look #:end? (eq? direction 'rtl)))
(define (font-of el) (look-ref (element-look el) 'font))

;; The line breaks a string may hold; each piece between them is a paragraph.
(define line-break #rx"\r\n|[\n\r\u2028\u2029]")
(define (paragraphs el) (regexp-split line-break (property el 'text)))
;; A word, or one character of a script written without spaces, which may wrap anywhere.
(define unbreakable #px"[\u2E80-\u9FFF\uF900-\uFAFF\uFF00-\uFFEF]|[^\\s\u2E80-\u9FFF\uF900-\uFAFF\uFF00-\uFFEF]+")

;; The natural size: on one line, or for a text that wraps, one for each of its paragraphs.
(define (natural-size el)
  (define-values (w h)
    (if (property el 'wrap?)
        (for/fold ([w 0] [h 0]) ([p (in-list (paragraphs el))])
          (define-values (pw ph) (text-size p (font-of el)))
          (values (max w pw) (+ h ph)))
        (text-size (property el 'text) (font-of el))))
  (size (max 1 (exact-ceiling w)) (+ (exact-ceiling h) 2)))

(define (widest-word el)
  (and (property el 'wrap?)
       (for/fold ([m 1]) ([word (in-list (regexp-match* unbreakable (property el 'text)))])
         (define-values (w h) (text-size word (font-of el)))
         (max m (exact-ceiling w)))))

;; The paragraphs laid out in lines at width w, kept until the text, the font or the width is another.
(define (wrapped el w)
  (define key (list (property el 'text) (font-of el) w))
  (define kept (element-datum el 'wrapped #f))
  (cond
    [(and kept (equal? (car kept) key)) (cdr kept)]
    [else
     (define layouts
       (for/list ([p (in-list (paragraphs el))])
         (lay-out-text (current-text-shaper) (list (styled-run p (font-of el) "black")) #:width w)))
     (hash-set! (element-data el) 'wrapped (cons key layouts))
     layouts]))

(define (layout el c)
  (define n (natural-size el))
  (bc-constrain c (if (and (property el 'wrap?) (< (bc-max-w c) (size-w n)))
                      (size (bc-max-w c)
                            (+ 2 (exact-ceiling (for/sum ([l (in-list (wrapped el (bc-max-w c)))]) (text-layout-height l)))))
                      n)))

;; Each line starts at the start edge: a left-to-right paragraph under a right-to-left element is set
;; against the right.
(define (draw-wrapped! g w h el)
  (define ink (look-ref (element-look el) 'foreground))
  (define rtl? (eq? (property el 'direction) 'rtl))
  (for/fold ([y 1]) ([l (in-list (wrapped el w))])
    (define inked (text-layout-in-ink l ink))
    (for ([line (in-list (text-layout-lines l))] [i (in-naturals)])
      (define top (+ y (layout-line-top line)))
      (when (<= (+ top (layout-line-height line)) (+ h 1))
        (draw-text-layout-line! g inked i
                                (if (and rtl? (not (text-layout-rtl? l))) (- w (layout-line-x line) (layout-line-width line)) 0)
                                top)))
    (+ y (text-layout-height l)))
  (void))

(define-element text
  #:properties (append look-properties (properties [text "" measure paint accessibility #:contract string?]
                                                   [wrap? #f measure paint #:contract boolean?]))
  #:content 'text
  #:intrinsic natural-size
  #:min-content widest-word
  #:layout layout
  #:paint (lambda (el g w h)
            (if (property el 'wrap?)
                (draw-wrapped! g w h el)
                (draw-text* g w h (property el 'text) (element-look el) #:direction (property el 'direction))))
  #:hit (lambda (el x y) (and (or (property el 'context-menu) (property el 'tooltip)) #t))
  #:role 'label
  #:semantics (lambda (el)
                (define s (property el 'text))
                (semantics #:role 'label #:name (and (not (string=? s "")) s) #:text s)))
