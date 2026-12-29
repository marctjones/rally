#lang racket/base
;; What the kit's two pickers of a colour share.
(require racket/contract/base racket/match "../../rally/main.rkt" "../../rally/draw.rkt" "../../rally/element.rkt" "../words.rkt")
(provide (contract-out
          [hex-of (-> color/c string?)]
          [draw-swatch (-> color/c procedure?)]
          [swatches (-> (listof (list/c string? any/c color/c)) signal? (-> any/c any) element?)]))

(define (hex-of c) (color->hex (parse-color c)))

(define ((draw-swatch color) g w h look)
  (gfx-set-smoothing! g 'smoothed)
  (fill-rounded-rect! g color 0 0 w h 4)
  (stroke-rounded-rect! g (look-ref look 'border) 1 0.5 0.5 (- w 1) (- h 1) 4)
  (gfx-set-smoothing! g 'aligned))

;; A radio group of colours. Each entry is a name, the value it stands for and the colour to show; chosen is the value that is.
(define (swatches entries chosen choose!)
  (wrap-row #:role 'radio-group #:roving 'horizontal #:name (kit-word 'colors) #:gap 2 #:line-gap 2 #:width 180
            (for/list ([e (in-list entries)])
              (match-define (list name value color) e)
              (button (canvas (draw-swatch color) #:width 20 #:height 20 #:border 'text-2)
                      #:name name #:tooltip name #:style-class 'subtle #:role 'radio-button #:toggle? #t #:min-width 0 #:padding-x 3
                      #:checked? (signal-map (lambda (now) (equal? now value)) chosen)
                      #:on-change (lambda (_) (choose! value))))))
