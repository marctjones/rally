#lang racket/base
;; Materials: a ground that lets through, blurred, what is behind it (layer 0; docs/DESIGN.md §6 "Paints, shadows and
;; opacity"; rally #262). A value, given where a paint is, as an element style's `background`; the root lays it.
;;
;;   (material (list (blur-filter 24) (saturate-filter 1.6) (tint-filter 'surface 0.72)) #:fallback 'surface)
;;       Rally's own glass: what the window shows under the element, through these filters (effect.rkt): a blur, a saturate and
;;       a tint, each once at most, laid in this order however they are given
;;   (material 'sidebar #:fallback 'surface)      the system's, of what is behind the window: one of system-materials
;;       fallback: the paint, or the name of a role or an effect of the theme's, that is there instead when there is no
;;       glass to be had; #f for nothing
;;
;; For the root:
;;   (material-shown m ...)   'system, 'glass or 'plain, its fallback. The one place where that is decided:
;;       #:plain? the person asks for high contrast or for less transparency; #:system the system's materials the host has,
;;       by name; #:blurs? the drawing backend blurs what is there; #:slow? the window's frames took too long with glass in them
;;   (material-glass m)  -> sigma, saturation and tint, a colour or a role's name with its amount, as three values
;;   (backdrop name rect radius dark? popup?)   where the host is to lay a material of the system's (tree/backdrop.rkt): rect in
;;       the window's points; radius of its corners; dark? for a dark theme, whatever the system's own look; popup?: behind the
;;       host's popup that is there, and not behind the window
;;   (map-material m of-colour of-fallback)   m with the tint's colour and the fallback as these make them
(require "../base/contract.rkt" racket/list "color.rkt" "effect.rkt" "../base/geom.rkt" "paint.rkt")
(define system-materials '(window sidebar menu popover hud titlebar))
(define system-material/c (apply or/c system-materials))
(define glass-kinds (list blur-filter? saturate-filter? tint-filter?))
(define glass-filters/c
  (and/c (listof (or/c blur-filter? saturate-filter? tint-filter?))
         (flat-named-contract 'each-kind-once (lambda (fs) (for/and ([kind? (in-list glass-kinds)]) (<= (count kind? fs) 1))))))
(define source/c (or/c system-material/c glass-filters/c))
(define fallback/c (or/c #f symbol? color/c gradient?))
(provide
 system-materials
 (contract-out
  [rename make-material material (-> source/c #:fallback fallback/c material?)]
  [material? (-> any/c boolean?)]
  [material-source (-> material? source/c)]
  [material-fallback (-> material? fallback/c)]
  [material-shown (-> material? #:plain? any/c #:system (listof symbol?) #:blurs? any/c #:slow? any/c (or/c 'system 'glass 'plain))]
  [material-glass (-> (and/c material? (lambda (m) (list? (material-source m)))) (values (>=/c 0) (>=/c 0) tint-filter?))]
  [struct backdrop ([name system-material/c] [rect rect?] [radius (>=/c 0)] [dark? boolean?] [popup? boolean?])]
  [map-material (-> material? (-> (or/c symbol? color/c) (or/c symbol? color/c)) (-> fallback/c fallback/c) material?)]))

(struct material (source fallback) #:transparent)
(struct backdrop (name rect radius dark? popup?) #:transparent)
(define (make-material source #:fallback fallback) (material source fallback))

(define (material-shown m #:plain? plain? #:system system #:blurs? blurs? #:slow? slow?)
  (define source (material-source m))
  (cond
    [plain? 'plain]
    [(symbol? source) (if (memq source system) 'system 'plain)]
    [(and blurs? (not slow?)) 'glass]
    [else 'plain]))

(define no-tint (tint-filter "#00000000"))
(define (material-glass m)
  (define fs (material-source m))
  (define (the kind? of default) (let ([f (findf kind? fs)]) (if f (of f) default)))
  (values (the blur-filter? blur-filter-sigma 0) (the saturate-filter? saturate-filter-amount 1) (the tint-filter? values no-tint)))

(define (map-material m of-colour of-fallback)
  (define source (material-source m))
  (material (if (symbol? source)
                source
                (for/list ([f (in-list source)]) (if (tint-filter? f) (tint-filter (of-colour (tint-filter-color f)) (tint-filter-amount f)) f)))
            (of-fallback (material-fallback m))))
