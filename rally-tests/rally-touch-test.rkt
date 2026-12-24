#lang racket/base
;; Fingers (rally #383): each has its own press; a tap clicks, a move scrolls what scrolls that way, a hold opens the menu.
(require rackunit racket/list "../rally/private/base/geom.rkt" "../rally/private/tree/element-author.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/controls/simple.rkt"
         "../rally/private/controls/menu.rkt" "../rally/private/elements/scroll-area.rkt" "../rally/private/elements/slider.rkt" "../rally/private/elements/button.rkt" "../rally/private/elements/stepper.rkt" "../rally/private/elements/split-pane.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/elements/list-view.rkt"
         "../rally/private/mechanisms/item-source.rkt" "../rally/private/elements/text.rkt"
         "../rally/private/host/headless.rkt" "../rally/private/theme/default.rkt")

(define log '())
(define (did! what) (lambda _ (set! log (cons what log))))
(define calm (fluent-theme #:reduced-motion? #t))
(define (show el #:theme [theme light-theme]) (set! log '()) (make-headless el #:width 200 #:height 100 #:theme theme))
(define (center el) (define b (element-absolute-bounds el)) (values (+ (rect-x b) (/ (rect-w b) 2)) (+ (rect-y b) (/ (rect-h b) 2))))
(define (down! hl x y [id 1]) (headless-down! hl x y #:device 'touch #:id id))
(define (move! hl x y [id 1]) (headless-move! hl x y #:device 'touch #:id id))
(define (up! hl x y [id 1]) (headless-up! hl x y #:device 'touch #:id id))

(test-case "a tap clicks, shows as pressed meanwhile, and hovers nowhere"
  (define b (button "OK" #:action (did! 'ok)))
  (define hl (show (column b)))
  (define-values (x y) (center b))
  (down! hl x y)
  (check-true (has-state? b 'pressed))
  (check-equal? log '())
  (up! hl x y)
  (check-equal? log '(ok))
  (check-false (has-state? b 'pressed))
  (check-false (has-state? b 'hover)))

(test-case "two fingers press two buttons, and neither takes the other's press"
  (define a (button "A" #:action (did! 'a))) (define b (button "B" #:action (did! 'b)))
  (define hl (show (row a b)))
  (define-values (ax ay) (center a)) (define-values (bx by) (center b))
  (down! hl ax ay 1) (down! hl bx by 2)
  (up! hl ax ay 1)
  (check-equal? log '(a))
  (check-true (has-state? b 'pressed))
  (up! hl bx by 2)
  (check-equal? log '(b a)))

(test-case "a finger that moves scrolls and clicks nothing; one that moves sideways holds a slider"
  (define buttons (for/list ([i 20]) (button (format "Row ~a" i) #:action (did! i))))
  (define s (slider #:value 0 #:on-change (did! 'slid)))
  (define area (scroll-area (apply column s buttons)))
  (define hl (show area #:theme calm))
  (down! hl 50 80) (move! hl 50 65) (move! hl 50 45) (up! hl 50 45)
  (check-equal? (scroll-area-offset area) 20 "from where it was seen to be a scroll")
  (check-equal? log '())
  (down! hl 50 40) (move! hl 50 70) (move! hl 50 95) (up! hl 50 95)
  (check-equal? (scroll-area-offset area) 0)
  (define-values (x y) (center s))
  (down! hl x y) (move! hl (+ x 30) y) (up! hl (+ x 30) y)
  (check-equal? (scroll-area-offset area) 0)
  (check-not-false (memq 'slid log)))

(test-case "a finger held opens the context menu, and lifting it chooses nothing"
  (define b (button "OK" #:action (did! 'ok) #:context-menu (list (menu-item "Copy" (did! 'copy)))))
  (define hl (show (column b)))
  (define-values (x y) (center b))
  (down! hl x y)
  (check-not-false (root-next-deadline (headless-root hl)))
  (headless-tick! hl 600)
  (check-equal? (length (root-overlays (headless-root hl))) 1)
  (up! hl x y)
  (check-equal? (length (root-overlays (headless-root hl))) 1)
  (check-equal? log '()))

(test-case "a scroll runs on after a flick, and a finger that comes down stops it"
  (define area (scroll-area (apply column (for/list ([i 60]) (button (format "Row ~a" i) #:action (did! i))))))
  (define hl (show area))
  (define r (headless-root hl))
  (down! hl 50 90) (for ([y '(75 55 35 15)]) (move! hl 50 y)) (up! hl 50 15)
  (define lifted (scroll-area-offset area))
  (check-not-false (root-next-deadline r))
  (headless-tick! hl 50)
  (check-true (> (scroll-area-offset area) lifted))
  (down! hl 50 50) (up! hl 50 50)
  (check-false (root-next-deadline r))
  (check-equal? log '() "the finger that stopped it tapped nothing"))

(test-case "under the touch density controls are large enough for a finger"
  (define touch (fluent-theme #:density 'touch))
  (define (extent el) (show el #:theme touch) (intrinsic-size (if (pair? (element-children el)) (car (element-children el)) el)))
  (for ([(name el) (in-hash (hash "button" (button "OK") "checkbox" (checkbox "Wrap") "switch" (switch "Dark") "slider" (slider #:value 1)
                                  "stepper" (stepper #:on-step void) "text field" (text-field "x")))])
    (define s (extent (column el)))
    (check-true (>= (size-h s) 40) (format "the height of a ~a" name))
    (check-true (>= (size-w s) 40) (format "the width of a ~a" name)))
  (define rows (list-view #:source (list-source '("a" "b"))))
  (show rows #:theme touch)
  (check-true (>= (rect-h (list-view-row-rect rows 0)) 40) "a list's row")
  (define split (split-pane #:position 80 (text "a") (text "b")))
  (define hl (show split #:theme touch))
  (check-eq? (root-hit (headless-root hl) 81 50) split)
  (check-eq? (root-hit (headless-root hl) 103 50) split "its divider is 24 wide"))
