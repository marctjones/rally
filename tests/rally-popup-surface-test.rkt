#lang racket/base
;; Popups that reach past the window's edge (rally #253), over the test backend with popups of its own: which overlays get
;; one, where it goes, what is painted in it and in the window, that the pointer over it is the window's, and when it closes.
(require rackunit racket/list racket/class
         "../action.rkt" "../signal.rkt" "../geom.rkt" "../element.rkt" "../layout.rkt" "../root.rkt"
         "../controls/simple.rkt" "../controls/menu.rkt" "../controls/choice.rkt" "../elements/popup.rkt" "../elements/text.rkt" "../elements/signal-view.rkt"
         "../theme/default.rkt"
         "../host/native/backend.rkt" "../host/native/driver.rkt" "../host/native/test-backend.rkt")

(define (drain! b) (for ([_ (in-range 4)]) (native-host-step! b #:timeout 0)))
;; a small window in the middle of a large display
(define (fixture tree #:w [w 200] #:h [h 100] #:scale [scale 1] #:x [x 600] #:y [y 400] #:popups? [popups? #t])
  (define-values (b ctl) (make-test-backend #:scale scale #:popups? popups?))
  (define nw (open-native-window b tree #:width w #:height h #:theme light-theme #:x x #:y y))
  (drain! b)
  (values b ctl nw (car (ctl 'windows))))
(define (bounds-of el) (define b (element-absolute-bounds el)) (list (rect-x b) (rect-y b) (rect-w b) (rect-h b)))
(define (click! b ctl h x y [button 'left])
  (ctl 'post! (host-pointer h 'pointer-move x y #f 0 '()))
  (ctl 'post! (host-pointer h 'pointer-down x y button 1 '()))
  (ctl 'post! (host-pointer h 'pointer-up x y button 1 '()))
  (drain! b))
(define (alpha bm x y)
  (define px (make-bytes 4))
  (send bm get-argb-pixels (inexact->exact (floor (* x (send bm get-backing-scale))))
        (inexact->exact (floor (* y (send bm get-backing-scale)))) 1 1 px #:unscaled? #t)
  (bytes-ref px 0))
(define (overlay-of nw) (car (root-overlays (native-window-root nw))))

(define fruits (for/list ([i (in-range 20)]) (format "Fruit ~a" i)))

(test-case "a choice longer than the window opens past its edge, whole, and one is chosen there"
  (define chosen (signal 0))
  (define c (choice fruits #:selection chosen #:on-change (lambda (i) (signal-set! chosen i)) #:name "Fruit"))
  (define-values (b ctl nw h) (fixture (column #:padding 8 #:align 'start c)))
  (define-values (cx cy) (let ([r (element-absolute-bounds c)]) (values (+ (rect-x r) 10) (+ (rect-y r) 10))))
  (click! b ctl h cx cy)
  (check-equal? (length (ctl 'popups h)) 1)
  (define p (car (ctl 'popups h)))
  (define list-el (overlay-of nw))
  (define at (bounds-of list-el))
  (check-true (> (+ (cadr at) (cadddr at)) 300) "it is as long as its rows")
  (check-equal? (take (ctl 'popup-place p) 2) (take at 2) "the root and the backend agree on the place")
  (define shown (car (ctl 'presents p)))
  (check-equal? (list (send (car shown) get-width) (send (car shown) get-height)) (drop (ctl 'popup-place p) 2))
  (check-equal? (alpha (car shown) (/ (caddr at) 2) (/ (cadddr at) 2)) 255)
  ;; a row far below the window
  (define-values (rx ry) (values (+ (car at) 20) (+ (cadr at) (- (cadddr at) 12))))
  (check-true (> ry 100))
  (define before (length (ctl 'presents p)))
  (ctl 'post! (host-pointer h 'pointer-move rx ry #f 0 '())) (drain! b)
  (check-true (> (length (ctl 'presents p)) before) "the row under the pointer is painted in the popup")
  (define damage (cadr (car (ctl 'presents p))))
  (for ([d (in-list damage)]) (check-true (and (>= (rect-y d) 0) (<= (rect-bottom d) (cadddr at))) "in the popup's own points"))
  (click! b ctl h rx ry)
  (check-equal? (signal-ref chosen) 19)
  (check-equal? (ctl 'popups h) '())
  (native-window-close! nw))

(test-case "a menu that fits stays in the window, and so does every one where the host has no popups"
  (define (menu-in w h popups?)
    (define t (column #:grow 1 #:context-menu (list (menu-item "Cut" void) (menu-item "Copy" void)) (text "x")))
    (define-values (b ctl nw hd) (fixture t #:w w #:h h #:popups? popups?))
    (click! b ctl hd 10 10 'right)
    (begin0 (list (length (ctl 'popups hd)) (bounds-of (overlay-of nw))) (native-window-close! nw)))
  (define roomy (menu-in 500 400 #t))
  (check-equal? (car roomy) 0)
  (check-equal? (take (cadr roomy) 2) '(10 10))
  (define tight (menu-in 60 40 #f))
  (check-equal? (car tight) 0)
  (check-true (<= (+ (cadr (cadr tight)) (cadddr (cadr tight))) 40) "cut to the window")
  (check-equal? (car (menu-in 60 40 #t)) 1))

(test-case "a context menu at the window's edge opens there, not shifted; at the display's edge it flips"
  (define (menu-at x)
    (define t (column #:grow 1 #:context-menu (list (menu-item "Cut" void) (menu-item "Copy" void)) (text "x")))
    (define-values (b ctl nw h) (fixture t #:x x))
    (click! b ctl h 195 95 'right)
    (begin0 (bounds-of (overlay-of nw)) (native-window-close! nw)))
  (check-equal? (take (menu-at 600) 2) '(195 95))
  (define flipped (menu-at 1240))
  (check-equal? (+ (car flipped) (caddr flipped)) 195 "to the left of the pointer"))

(test-case "a submenu of one that is past the edge is a popup too, and closing takes both"
  (define picked #f)
  (define t (column #:grow 1 #:context-menu (list (menu-submenu "More" (menu-item "Deep" (lambda () (set! picked #t)))) (menu-item "Copy" void)) (text "x")))
  (define-values (b ctl nw h) (fixture t))
  (click! b ctl h 190 90 'right)
  (define at (bounds-of (overlay-of nw)))
  (click! b ctl h (+ (car at) 20) (+ (cadr at) 14))
  (check-equal? (length (ctl 'popups h)) 2)
  (define sub (bounds-of (overlay-of nw)))
  (check-true (> (car sub) (car at)))
  (click! b ctl h (+ (car sub) 20) (+ (cadr sub) 14))
  (check-true picked)
  (check-equal? (ctl 'popups h) '())
  (native-window-close! nw))

(test-case "a tooltip at the window's bottom hangs below it, and takes no press"
  (define pressed 0)
  (define ok (button "OK" #:tooltip "Saves the file and closes the window" #:action (lambda () (set! pressed (add1 pressed)))))
  (define-values (b ctl nw h) (fixture (column #:align 'start ok) #:h 32))
  (ctl 'post! (host-pointer h 'pointer-move 20 15 #f 0 '())) (drain! b)
  (root-tick! (native-window-root nw) (+ (current-inexact-milliseconds) 1000)) (drain! b)
  (check-equal? (length (ctl 'popups h)) 1)
  (check-true (>= (cadr (bounds-of (root-tooltip (native-window-root nw)))) 32))
  (click! b ctl h 20 15)
  (check-equal? pressed 1)
  (check-equal? (ctl 'popups h) '() "a press hides it")
  (native-window-close! nw))

(define (rows s) (signal-view s (lambda (_) (apply column (for/list ([i (in-range (signal-ref s))]) (text (format "Row ~a" i)))))))
(test-case "a popup follows its content's size, and moves to a popup when it outgrows the window"
  (define open? (signal #t)) (define n (signal 1))
  (define-values (b ctl nw h) (fixture (column #:align 'start (button "Menu" (popup #:open? open? (rows n))))))
  (check-true (< (caddr (bounds-of (overlay-of nw))) 100) "no wider than its content")
  (check-equal? (ctl 'popups h) '())
  (signal-set! n 12) (drain! b)
  (define p (car (ctl 'popups h)))
  (define tall (cadddr (ctl 'popup-place p)))
  (check-true (> tall 100))
  (signal-set! n 14) (drain! b)
  (check-true (> (cadddr (ctl 'popup-place p)) tall))
  (check-equal? (send (car (car (ctl 'presents p))) get-height) (cadddr (ctl 'popup-place p)) "drawn anew at the new size")
  (signal-set! n 1) (drain! b)
  (check-equal? (ctl 'popups h) (list p) "it stays where it is until it closes")
  (signal-set! open? #f) (drain! b)
  (check-equal? (ctl 'popups h) '())
  (native-window-close! nw))

(test-case "right to left, it is aligned with its anchor's right edge"
  (define open? (signal #t))
  (define anchor (button "M" (popup #:open? open? #:placement 'below (column #:width 300 #:height 150 (text "x")))))
  (define-values (b ctl nw h) (fixture (column #:direction 'rtl #:align 'start anchor)))
  (define a (bounds-of anchor)) (define p (bounds-of (overlay-of nw)))
  (check-equal? (length (ctl 'popups h)) 1)
  (check-equal? (+ (car p) (caddr p)) (+ (car a) (caddr a)))
  (check-true (< (car p) 0))
  ;; its anchor moves with the window's width, and the popup with it
  (ctl 'resize! h 260 100) (drain! b)
  (check-equal? (bounds-of (overlay-of nw)) (list (+ (car p) 60) (cadr p) (caddr p) (cadddr p)))
  (native-window-close! nw))

(define (opened #:scale [scale 1] #:on-dismiss [on-dismiss void])
  (define-values (b ctl nw h)
    (fixture (column #:align 'start (button "Menu" (popup #:open? #t #:on-dismiss on-dismiss (column #:width 300 #:height 150 (text "x"))))) #:scale scale))
  (values b ctl nw h (car (ctl 'popups h))))

(test-case "a change of scale reaches an open popup (#67)"
  (define-values (b ctl nw h p) (opened))
  (ctl 'resize! h 200 100 2) (drain! b)
  (define bm (car (car (ctl 'presents p))))
  (check-equal? (send bm get-backing-scale) 2.0)
  (check-equal? (send bm get-width) 300)
  (native-window-close! nw))

(test-case "a new theme repaints it"
  (define-values (b ctl nw h p) (opened))
  (define before (length (ctl 'presents p)))
  (root-set-theme! (native-window-root nw) dark-theme) (drain! b)
  (check-true (> (length (ctl 'presents p)) before))
  (native-window-close! nw))

(test-case "menus close when the person turns to the title bar or to another window, and the popup with its window"
  (for ([event (list host-popups-dismissed (lambda (h) (host-focus h #f)))])
    (define dismissed 0)
    (define-values (b ctl nw h p) (opened #:on-dismiss (lambda () (set! dismissed (add1 dismissed)))))
    (ctl 'post! (event h)) (drain! b)
    (check-equal? dismissed 1)
    (check-equal? (ctl 'popups h) '())
    (native-window-close! nw))
  (define-values (b ctl nw h p) (opened))
  (native-window-close! nw)
  (check-equal? (ctl 'popups h) '()))

(test-case "a modal window closes its owner's menus"
  (define-values (b ctl nw h p) (opened))
  (define m (open-native-window b (text "m") #:owner nw #:modal? #t #:theme light-theme))
  (check-equal? (ctl 'popups h) '())
  (native-window-close! nw))

(test-case "a press outside both closes it"
  (define-values (b ctl nw h p) (opened))
  (click! b ctl h 190 5)
  (check-equal? (ctl 'popups h) '())
  (native-window-close! nw))
