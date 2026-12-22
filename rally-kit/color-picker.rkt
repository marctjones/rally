#lang racket/base
;; A colour picker (#240): swatches to choose from, a slider for each of red, green and blue, and the hexadecimal value,
;; all showing one colour.
;;
;;   (color-picker #:value ink #:on-change (lambda (hex) (signal-set! ink hex)))
;;
;; #:value is any colour, or a signal of one; #:on-change gets "#RRGGBB". The swatches are a radio group, each named in
;; words. #:colors gives others, as (cons name colour).
(require racket/contract/base racket/math "../main.rkt" "../draw.rkt" "../element.rkt" "words.rkt" "private/parts.rkt")
(provide color-picker)

(define (default-colors)
  (for/list ([name (in-list '(black gray white red orange yellow green teal blue purple pink brown))]
             [hex (in-list '("#000000" "#767676" "#FFFFFF" "#C50F1F" "#D83B01" "#FFB900" "#107C10" "#038387" "#0F6CBD"
                             "#5C2E91" "#C239B3" "#8E562E"))])
    (cons (kit-word name) hex)))

(define (hex-of c) (color->hex (parse-color c)))

(define ((draw-swatch color) g w h look)
  (fill-rounded-rect! g color 0 0 w h 4)
  (stroke-rounded-rect! g (look-ref look 'border) 1 0.5 0.5 (- w 1) (- h 1) 4))

(define color-picker
  (control-procedure 'color-picker stack-type #:without '(orientation)
    (properties [value "#000000" #:contract (or/c color/c signal?)]
                [on-change #f #:contract (or/c #f (takes/c (-> string? any)))]
                [colors #f #:contract (or/c #f (listof (cons/c string? color/c)))]
                [gap 8 #:contract (>=/c 0)])
    (lambda (opts pass)
      (define-values (current choose!) (choosing (hash-ref opts '#:value) (hash-ref opts '#:on-change)))
      (define colors (or (hash-ref opts '#:colors) (default-colors)))
      (define hex (signal-map hex-of current))
      (define (swatch name color)
        (define this (hex-of color))
        (button (canvas (draw-swatch this) #:width 20 #:height 20 #:border 'text-2)
                #:name name #:tooltip name #:style-class 'subtle #:role 'radio-button #:toggle? #t #:min-width 0 #:padding-x 3
                #:checked? (signal-map (lambda (now) (equal? now this)) hex)
                #:on-change (lambda (_) (choose! this))))
      (define (channel label part)
        (define (with n)
          (define c (parse-color (signal-peek current)))
          (color->hex (rgba (if (eq? part rgba-red) n (rgba-red c))
                            (if (eq? part rgba-green) n (rgba-green c))
                            (if (eq? part rgba-blue) n (rgba-blue c)))))
        (row #:gap 8 #:align 'center
             (text label #:width 48)
             (slider #:name label #:grow 1 #:min 0 #:max 255
                     #:value (signal-map (lambda (now) (part (parse-color now))) current)
                     #:on-change (lambda (n) (choose! (with (exact-round n)))))))
      (define (typed s)
        (if (regexp-match? #px"^#?[0-9a-fA-F]{6}$" s)
            (hex-of (if (regexp-match? #rx"^#" s) s (string-append "#" s)))
            (invalid (kit-word 'not-a-color))))
      (pass column #:role 'group #:gap (hash-ref opts '#:gap)
            (wrap-row #:role 'radio-group #:roving 'horizontal #:name (kit-word 'colors) #:gap 2 #:line-gap 2 #:width 180
                      (for/list ([c (in-list colors)]) (swatch (car c) (cdr c))))
            (channel (kit-word 'red-part) rgba-red)
            (channel (kit-word 'green-part) rgba-green)
            (channel (kit-word 'blue-part) rgba-blue)
            (row #:gap 8 #:align 'center
                 (canvas (signal-map draw-swatch hex) #:width 32 #:height 24 #:name hex #:border 'text-2)
                 (text-field hex #:name (kit-word 'hex) #:grow 1 #:parse typed #:on-change choose!))))))
