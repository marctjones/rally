#lang racket/base
;; Families of themes (layer 5; docs/DESIGN.md §6, "Families"): what makes one of Rally's themes look other than another. A
;; family is data: a few colours for light and a few for dark, and where it wants them, other corners, effects and rules.
;; Everything else, the density, the system's touches, the accent a person chose, high contrast, is fluent-theme's (default.rkt).
;;
;;   (theme-family 'paper "Paper" #:light seeds #:dark seeds #:metrics (hasheq) #:effects (hasheq) #:rules (hasheq))
;;       seeds: role -> colour, with 'window, 'surface and 'text at the least. 'accent is the family's own accent, and without
;;       it the person's is used. Any other role (colors.rkt) that is given wins over the one worked out
;;       rules: element type -> style rules, after the theme's own
;;   (theme-family-colors f scheme)       the seeds of a light or dark scheme
;;   rally-family                         the usual look
;;   theme-families                       it and the others that come with Rally, to choose from
;;   (find-theme-family id)               that one of them, or #f: what a program keeps among its settings is the id
;;
;; Text that a family's colours would make hard to read is moved until it can be read (colors.rkt, settled), and
;; rally-tests/rally-theme-test.rkt holds every family that comes with Rally to the contrast matrix.
(require "../base/contract.rkt" "../mechanisms/style.rkt" "../drawing/color.rkt" "../drawing/paint.rkt" "../drawing/style-rule.rkt"
         (only-in "../elements/grid-view.rkt" grid-view-style-names))
(define seeds/c (and/c (hash/c symbol? color/c #:immutable #t #:flat? #t)
                       (lambda (h) (for/and ([role (in-list '(window surface text))]) (hash-has-key? h role)))))
(provide
 (contract-out
  [theme-family (->* (symbol? string? #:light seeds/c #:dark seeds/c)
                     (#:metrics (hash/c symbol? real? #:immutable #t #:flat? #t) #:effects (hash/c symbol? any/c #:immutable #t #:flat? #t)
                      #:rules (hash/c symbol? (listof style-rule?) #:immutable #t #:flat? #t))
                     theme-family?)]
  [theme-family? (-> any/c boolean?)]
  [theme-family-id (-> theme-family? symbol?)]
  [theme-family-name (-> theme-family? string?)]
  [theme-family-colors (-> theme-family? (or/c 'light 'dark) hash?)]
  [theme-family-metrics (-> theme-family? hash?)]
  [theme-family-effects (-> theme-family? hash?)]
  [theme-family-rules (-> theme-family? hash?)]
  [rally-family theme-family?]
  [theme-families (listof theme-family?)]
  [find-theme-family (-> any/c (or/c #f theme-family?))]))

(struct family (id name light dark metrics effects rules) #:transparent)
(define (theme-family id name #:light light #:dark dark #:metrics [metrics (hasheq)] #:effects [effects (hasheq)] #:rules [rules (hasheq)])
  (family id name light dark metrics effects rules))
(define theme-family? family?)
(define theme-family-id family-id)
(define theme-family-name family-name)
(define (theme-family-colors f scheme) (if (eq? scheme 'light) (family-light f) (family-dark f)))
(define theme-family-metrics family-metrics)
(define theme-family-effects family-effects)
(define theme-family-rules family-rules)

;; ---- the families ----------------------------------------------------------------------------------------

(define (seeds window surface text accent . more) (apply hasheq 'window window 'surface surface 'text text 'accent accent more))
(define (corners small medium large) (hasheq 'radius-sm small 'radius-md medium 'radius-lg large 'radius-overlay large))

;; the usual one: cool greys and an indigo
(define rally-family
  (theme-family 'rally "Rally"
                #:light (seeds "#ECEFF5" "#FFFFFF" "#1B2030" "#3A48B5" 'control "#DCE1EC" 'control-hover "#D1D8E6")
                #:dark (seeds "#181B24" "#232733" "#E9ECF5" "#A3AEFA" 'control "#323849" 'control-hover "#3D4458")
                #:metrics (corners 7 8 12)))
;; warm, for long reading and writing
(define paper
  (theme-family 'paper "Paper"
                #:light (seeds "#F1E9DA" "#FBF6EB" "#3A2E24" "#8C3B2A")
                #:dark (seeds "#231D18" "#2E2620" "#EBDFCE" "#E3A27C")
                #:metrics (corners 3 3 5)))
(define forest
  (theme-family 'forest "Forest"
                #:light (seeds "#E6EDE2" "#F8FBF5" "#1B2A1F" "#2B6A3A")
                #:dark (seeds "#151F19" "#1E2C24" "#DCE9DC" "#8ACB8E")
                #:metrics (corners 6 6 10)))
(define harbor
  (theme-family 'harbor "Harbor"
                #:light (seeds "#E3EBF2" "#F8FBFE" "#12253A" "#0A5F7E")
                #:dark (seeds "#0E1A2C" "#16263F" "#DBE7F5" "#5BC7E5")
                #:metrics (corners 5 5 9)))
;; greys with no tint, which leave the colours of a picture or a drawing alone
(define graphite
  (theme-family 'graphite "Graphite"
                #:light (seeds "#D6D6D6" "#ECECEC" "#161616" "#3D3D3D")
                #:dark (seeds "#2A2A2A" "#383838" "#ECECEC" "#BDBDBD")
                #:metrics (corners 2 2 4)))
(define berry
  (theme-family 'berry "Berry"
                #:light (seeds "#F6E7EF" "#FFF9FC" "#34172A" "#A3246B")
                #:dark (seeds "#22121D" "#30192A" "#F6E2ED" "#F291C4")
                #:metrics (corners 9 10 14)))
;; square, with edges that catch the light from above, as desktops had them around 2000
(define classic
  (theme-family 'classic "Classic"
                #:light (seeds "#D6D2C9" "#FFFFFF" "#000000" "#0A246A" 'selection "#0A246A" 'on-selection "#FFFFFF" 'control "#D6D2C9" 'control-hover "#E2DFD8")
                #:dark (seeds "#33322F" "#1E1D1B" "#F2F0EA" "#9DB8F2" 'selection "#2C4A94" 'on-selection "#FFFFFF" 'control "#33322F" 'control-hover "#403F3B")
                #:metrics (hash-set (corners 0 0 0) 'menu-title-radius 0)
                #:effects (hasheq 'control-line (linear-gradient #:from 'top #:length 3 (list (cons 0 'surface) (cons 0.4 'surface) (cons 0.4 'stroke-strong) (cons 1 'stroke-strong))))
                ;; the ring of the active cell would not show on the full navy
                #:rules (hasheq 'grid-view (element-style #:for grid-view [#:part selected background 'selection-ground foreground 'text]))))

(define theme-families (list rally-family paper forest harbor graphite berry classic))
(define (find-theme-family id) (for/first ([f (in-list theme-families)] #:when (eq? id (family-id f))) f))
