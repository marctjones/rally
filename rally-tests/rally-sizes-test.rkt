#lang racket/base
;; What a control measures with comes from the theme (rally #437, #438): a theme with another control-height has another
;; size, the Mac's compact controls are 28, and each system's look and keys can be had here on any. Headless.
;; Current develop keeps sizes on control-height, current-host-os and current-key-os.
(require rackunit
         "../rally/private/base/geom.rkt" (except-in "../rally/private/base/host-os.rkt" current-host-os) (only-in (submod "../rally/private/base/host-os.rkt" checked) current-host-os) "../rally/private/tree/element-author.rkt" "../rally/private/tree/keys.rkt"
         "../rally/private/drawing/theme.rkt" "../rally/private/drawing/look.rkt" "../rally/private/theme/default.rkt"
         "../rally/private/host/headless.rkt" (only-in "../rally/main.rkt" slider button list-source list-view column)
         (only-in "../rally/private/paint-kit/base.rkt" ring-overflow)
         (only-in "../rally/private/elements/list-view.rkt" list-view-row-rect))

(define plain (rally-theme #:os 'linux))
(define (with-metrics . kvs)
  (make-theme #:colors (theme-colors plain) #:font (theme-font plain)
              #:metrics (let loop ([m (theme-metrics plain)] [xs kvs])
                          (if (null? xs) m (loop (hash-set m (car xs) (cadr xs)) (cddr xs))))
              #:controls default-control-themes
              #:effects (theme-effects plain)
              #:type (for/hasheq ([r (in-list '(body body-strong))]) (values r (theme-type plain r)))
              #:axes (theme-axes plain)))
(define (shown el theme) (make-headless (column #:align 'start el) #:width 400 #:height 300 #:theme theme) el)
(define (row-height l) (rect-h (list-view-row-rect l 1)))
(define (a-list) (list-view #:source (list-source '("One" "Two" "Three")) #:name "L" #:width 100 #:height 150))

(test-case "rows and controls have a height each"
  (define taller (with-metrics 'control-height 40))
  (check-true (>= (row-height (shown (a-list) plain)) (theme-metric plain 'control-height)))
  (check-true (>= (row-height (shown (a-list) taller)) 40))
  (define (button-height t) (rect-h (element-bounds (shown (button "OK") t))))
  (check-equal? (button-height plain) (theme-metric plain 'control-height))
  (check-equal? (button-height taller) 40))

(test-case "a slider has a length, and the ring's reach is the theme's"
  (define (slider-width t) (rect-w (element-bounds (shown (slider #:name "S") t))))
  (check-true (>= (slider-width plain) 160))
  (define (reach t)
    (define b (button "OK"))
    (define hl (make-headless (column #:padding 20 b) #:width 200 #:height 100 #:theme t))
    (headless-key! hl 'tab)
    (ring-overflow b))
  (check-equal? (reach plain) 3)
  (check-equal? (reach (rally-theme #:os 'macos)) 3 "the Mac's ring is wider and has no gap")
  (check-equal? (reach (with-metrics 'focus-width 4 'focus-gap 2)) 6))

(test-case "the Mac's compact controls are 28, and the other densities match the other systems"
  (define (height os density) (theme-metric (rally-theme #:os os #:density density) 'control-height))
  (check-equal? (height 'macos 'compact) 28)
  (check-equal? (height 'linux 'compact) 24)
  (check-equal? (height 'linux 'normal) (height 'windows 'normal))
  (check-equal? (height 'linux 'normal) 32)
  (for ([density (in-list '(normal touch))])
    (check-equal? (height 'macos density) (height 'linux density) (format "~a" density))))

(test-case "another system's look and keys, on this one"
  (for ([system (in-list '(macos windows linux ios android))])
    (parameterize ([current-host-os system]
                   [current-key-os (host-os->key-os system)])
      (check-equal? (theme-axis (rally-theme) 'os) system)
      (check-equal? (current-key-os) (host-os->key-os system))))
  (parameterize ([current-key-os 'macosx]) (check-equal? (current-key-os) 'macosx))
  (check-exn exn:fail:contract? (lambda () (current-host-os 'macosx))))

(test-case "a phone's look is for fingers"
  (for ([system (in-list '(ios android))])
    (check-equal? (theme-axis (rally-theme #:os system) 'density) 'touch)
    (check-equal? (theme-axis (rally-theme #:os system #:density 'compact) 'density) 'compact))
  (check-equal? (theme-axis (rally-theme #:os 'linux) 'density) 'compact)
  (check-equal? (map host-os->key-os '(ios android)) '(macosx unix)))
