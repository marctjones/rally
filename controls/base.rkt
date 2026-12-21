#lang racket/base
;; What every Rally control shares (layer 4; design §6): the look properties a control theme sets,
;; and the resolved look a painter is handed.
;;
;; A painter never reads a theme. It is called as (draw-<name> g w h look ...) with `look`, an
;; immutable hash of the element's look properties after precedence (animation, local, style,
;; theme, inherited, default) with theme names resolved to values: a colour role ('accent) to the
;; element's theme's colour, a metric name ('radius-md) to its metric, and a font of #f to the
;; theme's font. So a test paints any look it builds by hand, and controls hold no colour literals.
;;
;;   look-props                 the properties below, for a control's #:props
;;   (element-look el [part])   the resolved look; with a part, that part's control-theme rules
;;   (resolve-look-value t v)   one value resolved against theme t
(require racket/list racket/draw "../gfx.rkt" "../prop.rkt" "../element.rkt" "../theme.rkt" "../style.rkt" "../root.rkt")
(provide look-props element-look resolve-look-value look-ref measure-gfx-for)

;; background, border, foreground: a colour role or a colour; radius: a metric name or a number;
;; font: #f for the theme's, 'bold for its bold font, or a type role ('caption 'body 'body-strong
;; 'subtitle 'title 'display); focus: the focus ring's colour; border-width in pixels;
;; control-height: a box's height (a metric name, so density sets it).
(define look-props
  (props [background #f paint] [border #f paint] [foreground 'text paint] [focus 'accent paint]
         [radius 0 paint] [border-width 1 paint] [font #f measure paint]
         [control-height 'control-height measure paint]))
(define look-names (map prop-name look-props))

(define (resolve-look-value t v)
  (cond
    [(and (symbol? v) (hash-has-key? (theme-colors t) v)) (theme-color t v)]
    [(and (symbol? v) (hash-has-key? (theme-metrics t) v)) (theme-metric t v)]
    [else v]))

(define (element-look el [part #f])
  (define t (element-theme el))
  (cond
    [part
     ;; a part's rules, for the element's states and style class (the class's own, or its nearest
     ;; ancestor class's), resolved as the element's own are
     (define states (element-style-states el))
     (define sc (prop-ref el 'style-class))
     (define m
       (let loop ([c (element-class el)])
         (define-values (s th) (resolve-look t (eclass-name c) part states sc))
         (cond [(or (positive? (hash-count s)) (positive? (hash-count th)) (not (eclass-super c)))
                (for/fold ([m th]) ([(k v) (in-hash s)]) (hash-set m k v))]
               [else (loop (eclass-super c))])))
     (for/hasheq ([(k v) (in-hash m)]) (values k (resolve-font t k (resolve-look-value t v))))]
    [else
     (for/hasheq ([n (in-list look-names)])
       (values n (resolve-font t n (resolve-look-value t (prop-ref el n)))))]))

;; A font of #f is the theme's font; 'bold is its bold font; another symbol is a type role.
(define (resolve-font t k v)
  (cond [(not (eq? k 'font)) v] [(not v) (theme-font t)] [(eq? v 'bold) (theme-bold-font t)]
        [(symbol? v) (theme-type t v)] [else v]))
(define (look-ref look k [default #f]) (hash-ref look k default))

;; A surface to measure text on at the element's scale: Cairo lays text out at the device scale, so
;; text measured at 1x can come out 2 px wider at 2x and be shortened with "…" when drawn.
(define measure-surfaces (make-hash))
(define (measure-gfx-for el)
  (define s (prop-ref el 'scale))
  (hash-ref! measure-surfaces s (lambda () (image-gfx (make-bitmap 1 1 #:backing-scale s)))))
