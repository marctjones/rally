#lang racket/base
;; What a control measures with comes from the theme, and which system's conventions hold from one place (rally #471, #437, #438):
;; a theme with another metric has another size, and the look and keys of each system can be had here on any. Headless.
(require rackunit racket/list
         "../rally/private/base/geom.rkt" "../rally/private/base/this-system.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/tree/keys.rkt"
         "../rally/private/drawing/theme.rkt" "../rally/private/theme/default.rkt" "../rally/private/host/headless.rkt" (except-in "../rally/main.rkt" set-theme-source!) "../rally/editor.rkt"
         (only-in "../rally/private/paint-kit/base.rkt" ring-overflow))

;; light-theme on Linux with some metrics changed, as a theme built by hand has them
(define plain (fluent-theme #:os 'linux))
(define (with-metrics . kvs)
  (make-theme #:colors (theme-colors plain) #:font (theme-font plain) #:metrics (apply hash-set* (theme-metrics plain) kvs)
              #:controls default-control-themes #:effects (theme-effects plain) #:type (for/hasheq ([r (in-list '(body body-strong))]) (values r (theme-type plain r)))
              #:axes (theme-axes plain)))
(define (shown el theme) (make-headless (column #:align 'start el) #:width 400 #:height 300 #:theme theme) el)
(define (row-height l) (rect-h (list-view-row-rect l 1)))
(define (a-list) (list-view #:source (list-source '("One" "Two" "Three")) #:name "L" #:width 100 #:height 150))

(test-case "rows and controls have a height each"
  (define taller (with-metrics 'row-height 40))
  (check-equal? (row-height (shown (a-list) plain)) (theme-metric plain 'row-height))
  (check-equal? (row-height (shown (a-list) taller)) 40)
  (check-equal? (row-height (shown (a-list) (with-metrics 'control-height 40))) (theme-metric plain 'row-height) "a control's is not a row's")
  (define (button-height t) (rect-h (element-bounds (shown (button "OK") t))))
  (check-equal? (button-height taller) (button-height plain))
  (check-equal? (button-height (with-metrics 'control-height 40)) 40))

(test-case "a slider's length and the ring's reach are the theme's"
  (define (slider-width t) (rect-w (element-bounds (shown (slider #:name "S") t))))
  (check-equal? (- (slider-width (with-metrics 'slider-length 200)) (slider-width plain)) (- 200 (theme-metric plain 'slider-length)))
  (define (reach t)
    (define b (button "OK"))
    (define hl (make-headless (column #:padding 20 b) #:width 200 #:height 100 #:theme t))
    (headless-key! hl 'tab)
    (ring-overflow b))
  (check-equal? (reach plain) 3)
  (check-equal? (reach (fluent-theme #:os 'macos)) 3 "the Mac's ring is wider and has no gap")
  (check-equal? (reach (with-metrics 'focus-width 4 'focus-gap 2)) 6))

(test-case "the Mac's sizes: normal is as AppKit's large controls, the others as everywhere"
  (define (sizes os density) (define t (fluent-theme #:os os #:density density)) (map (lambda (m) (theme-metric t m)) '(control-height row-height mark-size)))
  (check-equal? (sizes 'macos 'normal) '(28 28 16))
  (check-equal? (sizes 'linux 'normal) (sizes 'windows 'normal))
  (check-equal? (first (sizes 'linux 'normal)) 32)
  (for ([density (in-list '(compact touch))]) (check-equal? (sizes 'macos density) (sizes 'linux density) (format "~a" density)))
  (check-equal? (theme-metric (fluent-theme #:os 'macos #:scheme 'high-contrast) 'focus-gap) 1 "in high contrast the ring keeps its gap"))

(test-case "another system's look and keys, on this one"
  (for ([system (in-list '(macos windows linux))] [keys (in-list '(macosx windows unix))])
    (parameterize ([current-system system])
      (check-equal? (theme-axis (fluent-theme) 'os) system)
      (check-equal? (current-key-os) keys)))
  (parameterize ([current-key-os 'macosx]) (check-equal? (current-system) 'macos "and the other way round"))
  (check-exn #rx"current-system" (lambda () (current-system 'macosx))))
