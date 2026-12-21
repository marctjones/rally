#lang racket/base
;; Rally's retained tree, properties, control themes, layout, input and the headless host
;; (the proving slice's first half, design §5, §6 and §12). No window: everything runs headless.
(require rackunit racket/class racket/draw racket/list
         "../rally/geom.rkt" "../rally/element.rkt" "../rally/layout.rkt" "../rally/style.rkt"
         "../rally/theme.rkt" "../rally/root.rkt" "../rally/input.rkt"
         "../rally/controls/base.rkt" "../rally/controls/simple.rkt" "../rally/theme/default.rkt"
         "../rally/host/headless.rkt")

;; A fixed-size leaf for layout tests.
(define-element boxy
  #:props (props [w 10 measure] [h 10 measure])
  #:intrinsic (lambda (el) (size (prop-ref el 'w) (prop-ref el 'h))))

(define (hex c) (if (string? c) c (format "#~a~a~a" (h2 (send c red)) (h2 (send c green)) (h2 (send c blue)))))
(define (h2 n) (string-upcase (if (< n 16) (format "0~x" n) (format "~x" n))))
(define (bounds el) (let ([b (element-bounds el)]) (list (rect-x b) (rect-y b) (rect-w b) (rect-h b))))
(define (lay el w h) (layout-child! el (tight w h)) (place-child! el 0 0) el)

(test-case "properties: the constructor, unknown names, precedence"
  (define b (boxy #:w 20 #:key 'k))
  (check-equal? (prop-ref b 'w) 20)
  (check-equal? (element-key b) 'k)
  (check-exn #rx"did you mean #:width" (lambda () (boxy #:widht 3)))
  ;; local over style over theme over default
  (define-values (v0 l0) (prop-level b 'grow))
  (check-equal? (list v0 l0) '(0 default))
  (set-element-maps! b (hasheq 'grow 2) (hasheq 'grow 1))
  (check-equal? (call-with-values (lambda () (prop-level b 'grow)) list) '(2 style))
  (set-element-maps! b (hasheq) (hasheq 'grow 1))
  (check-equal? (call-with-values (lambda () (prop-level b 'grow)) list) '(1 theme))
  (set-prop! b 'grow 5)
  (check-equal? (call-with-values (lambda () (prop-level b 'grow)) list) '(5 local))
  (set-anim-prop! b 'grow 7)
  (check-equal? (call-with-values (lambda () (prop-level b 'grow)) list) '(7 animation))
  (set-anim-prop! b 'grow #f)
  (clear-prop! b 'grow)
  (check-equal? (prop-ref b 'grow) 1))

(test-case "properties: inherited values come from the parent, then the root"
  (define leaf (boxy))
  (define s (stack (stack leaf)))
  (check-equal? (prop-ref leaf 'direction) 'ltr)
  (set-prop! s 'direction 'rtl)
  (check-equal? (call-with-values (lambda () (prop-level leaf 'direction)) list) '(rtl inherited))
  (define r (make-root s #:theme dark-theme))
  (check-eq? (element-theme leaf) dark-theme))

(test-case "stack: a column stretches across, a row shares leftover space by grow"
  (define a (boxy #:w 30 #:h 10)) (define b (boxy #:w 40 #:h 20))
  (define col (lay (stack #:gap 5 #:padding 2 a b) 100 200))
  (check-equal? (bounds a) '(2 2 96 10))
  (check-equal? (bounds b) '(2 17 96 20))
  (define c (boxy #:w 10)) (define d (boxy #:w 10 #:grow 1)) (define e (boxy #:w 10 #:grow 3))
  (lay (stack #:orientation 'horizontal c d e) 90 10)
  (check-equal? (map (lambda (x) (rect-w (element-bounds x))) (list c d e)) '(10 20 60))
  (check-equal? (map (lambda (x) (rect-x (element-bounds x))) (list c d e)) '(0 10 30)))

(test-case "stack: right to left, and alignment across"
  (define a (boxy #:w 10 #:h 4)) (define b (boxy #:w 20 #:h 4 #:align-self 'center))
  (lay (stack #:orientation 'horizontal #:direction 'rtl #:align 'start a b) 100 10)
  (check-equal? (bounds a) '(90 0 10 4))
  (check-equal? (bounds b) '(70 3 20 4)))

(test-case "stack: intrinsic size, and layout is cached until something changes"
  (define a (boxy #:w 30 #:h 10)) (define b (boxy #:w 40 #:h 20))
  (define s (stack #:gap 5 a b))
  (check-equal? (intrinsic-size s) (size 40 35))
  (set-prop! b 'h 30)
  (check-equal? (intrinsic-size s) (size 40 45) "a child's change reaches the parent's cached size")
  (lay s 100 100)
  (define before (element-size a))
  (check-eq? (layout-child! a (element-last-c a)) (element-size a) "same constraints, clean: the cached size")
  (check-equal? before (element-size a)))

(test-case "grid: pixel, auto and fractional tracks, spans, right to left"
  (define l1 (boxy #:w 50 #:h 10 #:grid-row 0 #:grid-column 0))
  (define f1 (boxy #:w 10 #:h 20 #:grid-row 0 #:grid-column 1))
  (define l2 (boxy #:w 70 #:h 10 #:grid-row 1 #:grid-column 0))
  (define wide (boxy #:w 10 #:h 10 #:grid-row 2 #:grid-column 0 #:column-span 2))
  (define g (grid #:columns (list auto (fr 1)) #:rows (list auto auto auto) #:column-gap 8 #:row-gap 4
                  l1 f1 l2 wide))
  (lay g 300 200)
  (check-equal? (bounds l1) '(0 0 70 20))
  (check-equal? (bounds f1) '(78 0 222 20))
  (check-equal? (bounds l2) '(0 24 70 10))
  (check-equal? (bounds wide) '(0 38 300 10))
  (set-prop! g 'direction 'rtl)
  (lay g 300 200)
  (check-equal? (bounds l1) '(230 0 70 20))
  (check-equal? (bounds f1) '(0 0 222 20)))

(test-case "place-child! rounds edges to device pixels, not sizes"
  (define a (boxy #:w 10 #:h 10))
  (define s (stack #:orientation 'horizontal #:gap 0.4 (boxy #:w 10.3) a))
  (lay s 100 10)
  (define b (element-bounds a))
  (check-equal? (rect-x b) 11 "10.7 rounds to 11 at 1x")
  (check-equal? (+ (rect-x b) (rect-w b)) 21 "the far edge rounds too: 20.7 to 21"))

(test-case "control themes: the last matching rule wins; states, parts and style classes"
  (define-values (s th) (resolve-look light-theme 'button #f '(hover) #f))
  (check-equal? (hash-ref th 'background) 'control-hover)
  (define-values (s2 th2) (resolve-look light-theme 'button #f '(hover) 'accent))
  (check-equal? (hash-ref th2 'background) 'accent-hover)
  (define-values (s3 th3) (resolve-look light-theme 'button #f '(hover disabled) 'accent))
  (check-equal? (hash-ref th3 'background) 'control-disabled "disabled comes last")
  (define-values (s4 th4) (resolve-look light-theme 'checkbox 'box '(checked) #f))
  (check-equal? (hash-ref th4 'background) 'accent)
  ;; memoised: the same state gives the same map
  (define-values (s5 th5) (resolve-look light-theme 'button #f '(hover) #f))
  (check-eq? th5 th)
  ;; the application's rules sit at the style level, above the control theme
  (define t (theme-refine light-theme 'button (list (rule* #:class 'danger 'background 'error))))
  (define-values (s6 th6) (resolve-look t 'button #f '() 'danger))
  (check-equal? (hash-ref s6 'background) 'error)
  (check-equal? (hash-ref th6 'background) 'control))

(test-case "a look resolves roles to the element's theme's colours; locals win"
  (define b (button "OK"))
  (define hl (make-headless (stack b) #:theme light-theme))
  (check-equal? (hex (hash-ref (element-look b) 'background)) "#FBFBFB")
  (check-equal? (hash-ref (element-look b) 'radius) (theme-metric light-theme 'radius-md))
  (set-prop! b 'background 'error)
  (headless-frame! hl)
  (check-equal? (hex (hash-ref (element-look b) 'background)) "#C42B1C")
  (set-prop! b 'theme dark-theme)
  (clear-prop! b 'background)
  (headless-frame! hl)
  (check-equal? (hex (hash-ref (element-look b) 'background)) "#2D2D2D"))

(test-case "input: hover, press, click, keyboard activation, focus and Tab"
  (define clicks 0)
  (define changes '())
  (define ok (button "OK" #:on-click (lambda (el e) (set! clicks (add1 clicks)))))
  (define wrap (checkbox "Wrap" #:on-change (lambda (el on?) (set! changes (cons on? changes)))))
  (define off (button "Off" #:enabled? #f))
  (define tree (stack #:padding 10 #:gap 6 #:align 'start ok wrap off (label "note")))
  (define hl (make-headless tree #:width 300 #:height 200 #:theme light-theme))
  (define r (headless-root hl))
  (define (center el) (let ([b (element-absolute-bounds el)]) (values (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2)))))
  (define-values (ox oy) (center ok))
  (headless-move! hl ox oy)
  (check-true (has-state? ok 'hover))
  (check-equal? (hex (hash-ref (element-look ok) 'background)) "#F6F6F6" "the hover rule applied")
  (headless-down! hl ox oy)
  (check-true (has-state? ok 'pressed))
  (check-eq? (root-focused r) ok "a press focuses")
  (headless-up! hl ox oy)
  (check-equal? clicks 1)
  (check-false (has-state? ok 'pressed))
  ;; released elsewhere: no click
  (headless-down! hl ox oy) (headless-up! hl 290 190)
  (check-equal? clicks 1)
  (headless-key! hl #\space)
  (check-equal? clicks 2 "Space presses the focused button")
  (headless-key! hl 'tab)
  (check-eq? (root-focused r) wrap)
  (headless-key! hl #\space)
  (check-equal? changes '(#t))
  (check-not-false (memq 'checked (element-style-states wrap)))
  (define-values (wx wy) (center wrap))
  (headless-click! hl wx wy)
  (check-equal? changes '(#f #t))
  (headless-key! hl 'tab)
  (check-eq? (root-focused r) ok "Tab skips the disabled button and the label, and wraps")
  (headless-key! hl 'tab #:mods '(shift))
  (check-eq? (root-focused r) wrap "Shift-Tab goes back")
  (define-values (fx fy) (center off))
  (headless-click! hl fx fy)
  (check-false (has-state? off 'pressed))
  (check-equal? (element-style-states off) '(disabled))
  (check-equal? (hex (hash-ref (element-look off) 'foreground)) "#A0A0A0"))

(test-case "events bubble to ancestors' handlers until one takes them"
  (define seen '())
  (define b (button "B"))
  (define inner (stack #:on-click (lambda (el e) (set! seen (cons 'inner seen)) #f) b))
  (define outer (stack #:on-click (lambda (el e) (set! seen (cons 'outer seen)) #t) inner))
  (define hl (make-headless outer #:theme light-theme))
  (define b* (element-absolute-bounds b))
  (headless-click! hl (+ (rect-x b*) 5) (+ (rect-y b*) 5))
  (check-equal? seen '(outer inner)))

(test-case "frames: damage is the changed element, merged, at most six rectangles"
  (define kids (for/list ([i 10]) (checkbox (format "Item ~a" i))))
  (define hl (make-headless (apply stack #:padding 4 kids) #:width 300 #:height 400 #:theme light-theme))
  (define r (headless-root hl))
  (check-false (root-needs-frame? r))
  (set-prop! (list-ref kids 3) 'checked? #t)
  (define d (headless-frame! hl))
  (check-equal? (length d) 1)
  (check-equal? (car d) (element-absolute-bounds (list-ref kids 3)))
  (for ([k kids] [i (in-naturals)] #:when (even? i)) (set-prop! k 'checked? #t))
  (check-true (<= (length (headless-frame! hl)) 6)))

(define (exact-round* x) (inexact->exact (round x)))
(define (ground-bytes t)
  (define c (theme-color t 'window))
  (bytes 255 (send c red) (send c green) (send c blue)))

(test-case "every control lays out and paints at 1x, 1.5x and 2x, light and dark"
  (for* ([scale '(1 1.5 2)] [t (list light-theme dark-theme)])
    (define tree (stack #:padding 8 #:gap 4 #:align 'start
                        (label "Label") (label "Quiet" #:style-class 'secondary)
                        (button "Default") (button "Accent" #:style-class 'accent) (button "Off" #:enabled? #f)
                        (checkbox "On" #:checked? #t) (checkbox "Off")))
    (define hl (make-headless tree #:width 200 #:height 260 #:scale scale #:theme t))
    (define bm (headless-bitmap hl))
    (check-equal? (send bm get-width) 200)
    (check-= (send bm get-backing-scale) scale 0)
    ;; something other than the ground was drawn where the accent button is
    (define ab (element-absolute-bounds (list-ref (element-children tree) 3)))
    (define px (make-bytes 4))
    (send bm get-argb-pixels (exact-round* (+ (rect-x ab) 8)) (exact-round* (+ (rect-y ab) (/ (rect-h ab) 2))) 1 1 px)
    (check-not-equal? (bytes->list px) (bytes->list (ground-bytes t)) (format "accent button painted at ~ax" scale))
    (send bm get-argb-pixels 1 1 1 1 px)
    (check-equal? (bytes->list px) (bytes->list (ground-bytes t)) "the window ground is painted")))

