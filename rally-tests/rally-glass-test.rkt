#lang racket/base
;; What the root does with materials and with the host's popups (docs/DESIGN.md §6 "Paints, shadows and opacity"; rally #262, #330,
;; #496): glass that is too slow gives way to its fallback, the host is told where its own materials go, and a popup is painted once.
(require rackunit "pixels.rkt"
         "../rally/private/drawing/effect.rkt" "../rally/private/base/geom.rkt" "../rally/private/drawing/gfx.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/drawing/material.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/style.rkt" "../rally/private/drawing/theme.rkt"
         "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt")

(define (ground-of color) (lambda (el g w h) (fill-rect! g color 0 0 w h)))
(define (pixel hl x y) (let ([px (make-bytes 4)]) (get-argb-pixels (headless-picture hl) x y 1 1 px) (cdr (bytes->list px))))
(define (themed m) (theme-refine light-theme 'pane (element-style [background m])))

;; ---- glass ------------------------------------------------------------------------------------------

(define glass (material (list (blur-filter 4) (tint-filter "white" 0.5)) #:fallback "red"))
(define red '(255 0 0))

;; A pane of glass over a blue ground, which takes `busy` ms to draw.
(define (glazed)
  (define busy 0)
  (define under (column #:width 200 #:height 100 #:backdrop (lambda (el g w h) (sleep (/ busy 1000)) (fill-rect! g "blue" 0 0 w h))
                        (column #:style 'pane #:width 100 #:height 50)))
  (define hl (make-headless (column #:align 'start under) #:width 200 #:height 100 #:theme (themed glass)))
  (define (frame! ms) (set! busy ms) (invalidate! under '(paint)) (headless-frame! hl))
  (values hl frame!))

(test-case "after three slow frames in a row the window shows the fallback of its glass, and keeps it"
  (define-values (hl frame!) (glazed))
  (define (plain?) (equal? (pixel hl 50 25) red))
  (check-false (plain?))
  (frame! 45) (frame! 45)
  (check-false (plain?) "two are not enough")
  (frame! 45) (headless-frame! hl)
  (check-true (plain?))
  (for ([_ 4]) (frame! 0))
  (check-true (plain?) "it does not go to and fro"))

(test-case "slow frames with a quick one between them leave the glass"
  (define-values (hl frame!) (glazed))
  (for ([_ 3]) (frame! 45) (frame! 45) (frame! 0))
  (headless-frame! hl)
  (check-not-equal? (pixel hl 50 25) red))

;; ---- the system's materials -------------------------------------------------------------------------

(test-case "the host is told where its materials are, each time that changes, and of none at the end"
  (define told '())
  (define pane (column #:style 'pane #:width 60 #:height 40))
  (define hl (make-headless (column #:align 'start #:padding 10 pane) #:width 200 #:height 100 #:theme (themed (material 'sidebar #:fallback "red"))))
  (define r (headless-root hl))
  (check-equal? (pixel hl 30 30) red "a host that has none")
  (root-set-backdrops! r '(sidebar) (lambda (bs) (set! told (cons bs told))))
  (headless-frame! hl)
  (check-equal? told (list (list (backdrop 'sidebar (rect 10 10 60 40) 0 #f #f))))
  (check-not-equal? (pixel hl 30 30) red)
  (headless-frame! hl)
  (check-equal? (length told) 1 "nothing changed")
  (set-property! pane 'width 80)
  (headless-frame! hl)
  (check-equal? (car told) (list (backdrop 'sidebar (rect 10 10 80 40) 0 #f #f)))
  (set-property! pane 'visible? #f)
  (headless-frame! hl)
  (check-equal? (car told) '())
  (set-property! pane 'visible? #t)
  (headless-frame! hl)
  (root-close! r)
  (check-equal? (car told) '()))

(test-case "a host with other materials is told of none, and the fallback shows"
  (define told '())
  (define hl (make-headless (column #:align 'start (column #:style 'pane #:width 60 #:height 40)) #:width 200 #:height 100
                            #:theme (themed (material 'sidebar #:fallback "red"))))
  (root-set-backdrops! (headless-root hl) '(menu) (lambda (bs) (set! told (cons bs told))))
  (headless-frame! hl)
  (check-equal? (pixel hl 30 30) red)
  (check-equal? (filter pair? told) '()))

;; ---- the host's popups ------------------------------------------------------------------------------

(test-case "a popup of the host's is painted once where the rectangles to paint overlap"
  (define hl (make-headless (column) #:width 100 #:height 60 #:theme (fluent-theme #:reduced-motion? #t)))
  (define r (headless-root hl))
  (root-set-popup-host! r (popup-host (lambda () (values 400 400)) (lambda (el anchor w h placement direction margins) (values 0 60)) void))
  ;; what lets half of what is below it through would be darker where it is laid twice
  (define half (column #:width 80 #:height 100 #:backdrop (ground-of "#800000FF")))
  (root-open-overlay! r half #:anchor (rect 0 50 10 10))
  (headless-frame! hl)
  (define box (element-absolute-bounds half))
  (define (painted . rects)
    (define i (make-image 80 100))
    (define f (image-frame i))
    (check-true (root-paint-popup! r half f rects))
    (define px (make-bytes (* 4 80 100)))
    (get-argb-pixels f 0 0 80 100 px)
    px)
  (define (part x y w h) (rect (+ (rect-x box) x) (+ (rect-y box) y) w h))
  (define whole (painted (part 0 0 80 100)))
  (check-true (< 0 (bytes-ref whole 0) 255) "what is below shows through")
  (check-true (equal? (painted (part 0 0 80 60) (part 0 40 80 60)) whole) "they overlap")
  (check-true (equal? (painted (part 0 0 80 50) (part 0 50 80 50)) whole) "they touch"))
