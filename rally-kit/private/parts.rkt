#lang racket/base
;; What several controls of the kit share.
(require racket/contract/base "../../rally/main.rkt" "../../rally/draw.rkt" "../../rally/element.rkt")
(provide (contract-out
          [->signal (-> any/c signal?)]
          [choosing (-> any/c (or/c #f procedure?) (values signal? (-> any/c any)))]
          [ground (->* (#:fill (or/c #f symbol?)) (#:line (or/c #f symbol?) #:radius (or/c symbol? (>=/c 0)))
                       (-> element? gfx? real? real? any))]))

;; What a keyword was given, as a signal: a value that is none gets a signal of the control's own.
(define (->signal v) (if (signal? v) v (signal v)))

;; For a control that shows a value and reports another: the value as a signal, and what a person's choice calls. A signal the
;; control was given is the application's to set; one of its own it sets.
(define (choosing given on-change)
  (define current (->signal given))
  (values current
          (lambda (v)
            (unless (equal? v (signal-peek current))
              (unless (signal? given) (signal-set! current v))
              (when on-change (on-change v))))))

;; A #:backdrop: a rounded ground and its edge, in the theme's colours of these names. radius: a number, one of the theme's metrics by
;; its name, or 'round: its ends are half circles.
(define ((ground #:fill fill #:line [line #f] #:radius [radius 4]) el g w h)
  (define (color name) (theme-color (element-theme el) name))
  (define r (cond [(eq? radius 'round) (/ (min w h) 2)] [(symbol? radius) (theme-metric (element-theme el) radius)] [else radius]))
  (gfx-set-smoothing! g 'smoothed)   ; aligned, the outline would end a pixel short of the ground
  (when fill (fill-rounded-rect! g (color fill) 0 0 w h r))
  (when line (stroke-rounded-rect! g (color line) 1 0.5 0.5 (- w 1) (- h 1) r))
  (gfx-set-smoothing! g 'aligned))
