#lang racket/base
;; The tooltip (layer 2; design §11, Tier 1): the small box of text the root shows over an element
;; whose 'tooltip property is a string, after the pointer rests on it. The root owns when it shows
;; (root.rkt); this is only what it is. It lives below the controls so the root can make one, so
;; its painter reads the theme's roles itself (surface, stroke, text, the caption type) rather than
;; an element style.
;;
;; A text wider than tooltip-max-width goes on more lines, and a line break in it starts another.
;;
;;   (make-tooltip text theme)   an element; theme: the hovered element's theme (a value or thunk)
(require "../base/contract.rkt" racket/math "../base/geom.rkt" "../drawing/gfx.rkt" "../tree/element.rkt" "../tree/semantics.rkt" "../drawing/theme.rkt" "../drawing/text-layout.rkt" racket/string)
(provide tooltip-type
         (contract-out
          [make-tooltip (-> string? (or/c #f theme? (-> theme?)) tooltip?)]
          [tooltip? (-> any/c boolean?)]
          [tooltip-max-width (and/c real? positive?)]))

(define pad-x 8) (define pad-y 5)
(define tooltip-max-width 320)

(define (theme-of el) (let ([t (property el 'theme)]) (if (procedure? t) (t) (or t (current-theme)))))
(define (font-of el) (theme-type (theme-of el) 'caption))

;; Its paragraphs in lines, kept while the text and the font stay. One of thousands of characters is cut: it is read at a glance.
(define longest 1000)
(define (laid-out el)
  (define key (cons (property el 'text) (font-of el)))
  (define kept (element-datum el 'laid-out #f))
  (cond
    [(and kept (equal? (car kept) key)) (cdr kept)]
    [else
     (define text (let ([t (car key)]) (if (> (string-length t) longest) (string-append (substring t 0 longest) "\u2026") t)))
     (define all
       (for/list ([p (in-list (string-split text #px"\r?\n" #:trim? #f))])
         (lay-out-text (list (styled-run p (cdr key) "black")) #:width (- tooltip-max-width (* 2 pad-x)))))
     (hash-set! (element-data el) 'laid-out (cons key all))
     all]))

(define-element tooltip
  #:properties (properties [text "" measure paint accessibility #:contract string?])
  #:content 'text
  #:intrinsic (lambda (el)
                (define all (laid-out el))
                (size (+ (exact-ceiling (apply max 0 (map text-layout-width all))) (* 2 pad-x))
                      (+ (exact-ceiling (for/sum ([l (in-list all)]) (text-layout-height l))) (* 2 pad-y))))
  #:paint (lambda (el g w h)
            (define t (theme-of el))
            (define r (theme-metric t 'radius-md))
            (gfx-set-smoothing! g 'smoothed)
            (fill-rounded-rect! g (theme-color t 'surface) 0 0 w h r)
            (stroke-rounded-rect! g (theme-color t 'stroke-strong) 1 0.5 0.5 (- w 1) (- h 1) r)
            (gfx-set-smoothing! g 'aligned)
            (for/fold ([y pad-y]) ([l (in-list (laid-out el))])
              (draw-text-layout! g (text-layout-in-ink l (theme-color t 'text)) pad-x y)
              (+ y (text-layout-height l)))
            (void))
  #:hit (lambda (el x y) #f)
  #:role 'tooltip
  #:semantics (lambda (el) (semantics #:role 'tooltip #:name (property el 'text) #:text (property el 'text))))

(define (make-tooltip text theme) (tooltip text #:theme theme))
