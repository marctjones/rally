#lang racket/base
;; Rally's racket/gui host: a tree in one canvas, driven by racket/gui's own event objects.
;; The window is never shown (tests do not take the screen); frames run by hand.
(require rackunit racket/class racket/gui/base
         "../rally/geom.rkt" "../rally/element.rkt" "../rally/layout.rkt" "../rally/root.rkt"
         "../rally/controls/simple.rkt" "../rally/controls/text-input.rkt" "../rally/theme/default.rkt"
         "../rally/host/gui/surface.rkt")

(test-case "a surface runs frames and routes racket/gui's mouse and key events"
  (define clicks 0)
  (define ok (button "OK" #:on-click (lambda (el e) (set! clicks (add1 clicks)))))
  (define name (text-input))
  (define f (new frame% [label "rally"] [width 320] [height 200]))
  (define s (new rally-surface% [parent f] [tree (stack #:padding 10 #:gap 6 #:align 'start ok name)]
                 [theme light-theme] [min-width 300] [min-height 160]))
  (send f reflow-container)
  (send s run-frame!)
  (define r (send s get-root))
  (check-true (> (rect-w (element-bounds ok)) 0))
  (define b (element-absolute-bounds ok))
  (define (mouse type) (new mouse-event% [event-type type] [x (+ (rect-x b) 10)] [y (+ (rect-y b) 10)]
                            [left-down (eq? type 'left-down)]))
  (send s on-event (mouse 'motion))
  (send s on-event (mouse 'left-down))
  (send s on-event (mouse 'left-up))
  (check-equal? clicks 1)
  (check-eq? (root-focused r) ok)
  (send s on-char (new key-event% [key-code #\tab]))
  (check-eq? (root-focused r) name)
  (for ([c "hi"]) (send s on-char (new key-event% [key-code c])))
  (check-equal? (text-input-value name) "hi")
  (check-equal? (gui-key->rally #\return) 'enter)
  (check-equal? (gui-key->rally 'next) 'page-down))
