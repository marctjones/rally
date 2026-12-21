#lang racket/base
;; The native host driver (host/native/driver.rkt) over the test backend: what every OS backend
;; relies on. Frames are paced by the backend's frame clock, input reaches the tree, the bitmap
;; follows the window's (fractional) scale, the accessibility bridge gets the tree and its actions
;; run, and the theme follows the desktop's appearance. No window system needed.
(require rackunit racket/list racket/class racket/draw
         "../geom.rkt" "../element.rkt" "../layout.rkt" "../root.rkt" "../accessibility-bridge.rkt"
         "../controls/simple.rkt" "../controls/menu.rkt" "../elements/text-field.rkt"
         "../theme/default.rkt"
         "../host/native/backend.rkt" "../host/native/driver.rkt" "../host/native/test-backend.rkt")

(define (fixture #:scale [scale 1] #:follow? [follow? #f])
  (define-values (b ctl) (make-test-backend #:scale scale))
  (define pressed 0)
  (define ok (button "OK" #:action (lambda () (set! pressed (add1 pressed)))))
  (define field (text-field ""))
  (define nw (open-native-window b (column #:padding 8 #:gap 8 ok field) #:title "Test" #:width 300 #:height 200
                                 #:theme (if follow? #f light-theme)
                                 #:follow-appearance (and follow? (lambda (m) (if (eq? m 'dark) dark-theme light-theme)))))
  (values b ctl nw ok field (lambda () pressed)))

(define (drain! b) (native-host-step! b #:timeout 0) (native-host-step! b #:timeout 0))
(define (centre el)
  (define a (element-absolute-bounds el))
  (values (+ (rect-x a) (/ (rect-w a) 2)) (+ (rect-y a) (/ (rect-h a) 2))))

(test-case "the first frame comes from the backend's frame clock and presents the whole window"
  (define-values (b ctl nw ok field pressed) (fixture))
  (define h (car (ctl 'windows)))
  (check-equal? (ctl 'presents h) '() "nothing is drawn before the frame clock ticks")
  (drain! b)
  (define p (ctl 'presents h))
  (check-equal? (length p) 1)
  (check-equal? (cadr (car p)) (list (rect 0 0 300 200)))
  (drain! b)
  (check-equal? (length (ctl 'presents h)) 1 "no frame without a change"))

(test-case "a burst of input costs one frame"
  (define-values (b ctl nw ok field pressed) (fixture))
  (define h (car (ctl 'windows)))
  (drain! b)
  (define-values (x y) (centre ok))
  (for ([i (in-range 20)]) (ctl 'post! (host-pointer h 'pointer-move (+ x (modulo i 3)) y #f 0 '())))
  (drain! b)
  (check-equal? (length (ctl 'presents h)) 2))

(test-case "a click and typed text reach the tree"
  (define-values (b ctl nw ok field pressed) (fixture))
  (define h (car (ctl 'windows)))
  (drain! b)
  (define-values (x y) (centre ok))
  (ctl 'post! (host-pointer h 'pointer-down x y 'left 1 '()))
  (ctl 'post! (host-pointer h 'pointer-up x y 'left 1 '()))
  (drain! b)
  (check-equal? (pressed) 1)
  (define-values (fx fy) (centre field))
  (ctl 'post! (host-pointer h 'pointer-down fx fy 'left 1 '()))
  (ctl 'post! (host-pointer h 'pointer-up fx fy 'left 1 '()))
  (ctl 'post! (host-text h 'commit "héllo" 0 0))
  (ctl 'post! (host-key h 'key-down 'backspace '()))
  (drain! b)
  (check-equal? (text-field-value field) "héll"))

(test-case "a resize and a fractional scale give a bitmap of the window's device pixels"
  (define-values (b ctl nw ok field pressed) (fixture))
  (define h (car (ctl 'windows)))
  (drain! b)
  (ctl 'resize! h 401 301 1.25)
  (drain! b)
  (define bm (car (car (ctl 'presents h))))
  (check-equal? (send bm get-backing-scale) 1.25)
  (check-equal? (list (send bm get-width) (send bm get-height)) '(401 301))
  (check-equal? (root-scale (native-window-root nw)) 1.25)
  (check-equal? (list (root-width (native-window-root nw)) (root-height (native-window-root nw))) '(401 301)))

(test-case "the accessibility bridge gets the tree, and its press runs on the driver's thread"
  (define-values (b ctl nw ok field pressed) (fixture))
  (define h (car (ctl 'windows)))
  (drain! b)
  (define u (last (ctl 'accessibility h)))
  (check-true (accessibility-update? u))
  (check-true (> (length (accessibility-update-nodes u)) 2))
  (ctl 'post! (host-accessibility-action h (element-id ok) 'press #f))
  (drain! b)
  (check-equal? (pressed) 1))

(test-case "the theme follows the desktop's appearance"
  (define-values (b ctl nw ok field pressed) (fixture #:follow? #t))
  (define h (car (ctl 'windows)))
  (drain! b)
  (define r (native-window-root nw))
  (check-eq? (element-theme (root-element r)) light-theme)
  (ctl 'appearance! 'dark)
  (drain! b)
  (check-eq? (element-theme (root-element r)) dark-theme)
  (check-equal? (cadr (car (ctl 'presents h))) (list (rect 0 0 300 200)) "the whole window is repainted"))

(test-case "a context menu opened and closed 500 times leaves no overlay, element or frame behind"
  (define-values (b ctl) (make-test-backend))
  (define target (button "Wrap" #:context-menu (lambda () (menu (list (menu-item "Copy" void) (menu-item "Paste" void))))))
  (define nw (open-native-window b (column #:padding 8 target) #:width 300 #:height 200 #:theme light-theme))
  (define h (car (ctl 'windows)))
  (drain! b)
  (define r (native-window-root nw))
  (define-values (x y) (centre target))
  (define n0 (length (element-descendants (root-element r))))
  (for ([i (in-range 500)])
    (ctl 'post! (host-pointer h 'pointer-down x y 'right 1 '()))
    (ctl 'post! (host-pointer h 'pointer-up x y 'right 1 '()))
    (drain! b)
    (check-equal? (length (root-overlays r)) 1)
    (ctl 'post! (host-key h 'key-down 'escape '()))
    (drain! b))
  (check-equal? (root-overlays r) '())
  (check-equal? (length (element-descendants (root-element r))) n0))

(test-case "closing the window detaches it"
  (define-values (b ctl nw ok field pressed) (fixture))
  (define h (car (ctl 'windows)))
  (ctl 'post! (host-close h))
  (drain! b)
  (check-equal? (ctl 'windows) '())
  (native-host-run! b)   ; returns: no window is open
  (check-true #t))

(test-case "the window hears when it becomes the key window and when it stops"
  (define-values (b ctl) (make-test-backend))
  (define heard '())
  (define nw (open-native-window b (column (button "OK")) #:title "Test" #:width 200 #:height 100
                                 #:on-activate (lambda (on?) (set! heard (cons on? heard)))))
  (define h (native-window-handle nw))
  (ctl 'post! (host-focus h #t))
  (ctl 'post! (host-focus h #f))
  (drain! b)
  (check-equal? (reverse heard) '(#t #f))
  (native-window-close! nw))

(test-case "a backend may give its size in flonum points (AppKit does): the root and its bitmaps are exact"
  (define-values (b ctl) (make-test-backend))
  (define el (button "OK"))
  (define nw (open-native-window b (column el) #:width 760.0 #:height 160.4 #:theme light-theme))
  (drain! b)
  (define r (native-window-root nw))
  (check-equal? (list (root-width r) (root-height r)) '(760 161))
  (check-true (andmap exact? (let ([bb (element-bounds el)]) (list (rect-x bb) (rect-y bb) (rect-w bb) (rect-h bb)))))
  (define bm (car (car (ctl 'presents (car (ctl 'windows))))))
  (check-equal? (list (send bm get-width) (send bm get-height)) '(760 161))
  (ctl 'resize! (car (ctl 'windows)) 500.0 300.7)
  (drain! b)
  (check-equal? (list (root-width r) (root-height r)) '(500 301)))

(test-case "queued thunks and one-shot timers run on the host's thread, in order; a cancelled timer does not"
  (define-values (b ctl nw ok field pressed) (fixture))
  (define ran '())
  (define (note! x) (set! ran (cons x ran)))
  (native-host-queue! b (lambda () (note! 'a) (native-host-queue! b (lambda () (note! 'c)))))
  (native-host-queue! b (lambda () (note! 'b)))
  (native-host-step! b #:timeout 0)
  (check-equal? (reverse ran) '(a b c) "a thunk queued by a queued thunk runs in the same turn")
  (set! ran '())
  (native-host-after! b 30 (lambda () (note! 'late)))
  (native-host-after! b 10 (lambda () (note! 'early)))
  (define cancel (native-host-after! b 20 (lambda () (note! 'cancelled))))
  (cancel)
  (define t0 (current-inexact-milliseconds))
  (let loop () (when (and (< (length ran) 2) (< (current-inexact-milliseconds) (+ t0 1000))) (native-host-step! b #:timeout 0.5) (loop)))
  (check-equal? (reverse ran) '(early late))
  (check-true (>= (- (current-inexact-milliseconds) t0) 25) "the loop waited for the timer, not longer than needed")
  ;; another Racket thread may queue work; the loop wakes for it
  (set! ran '())
  (thread (lambda () (sleep 0.05) (native-host-queue! b (lambda () (note! 'from-thread)))))
  (native-host-step! b #:timeout 2)
  (check-equal? ran '(from-thread)))

(test-case "the clipboard and file dialogs go through the backend"
  (define-values (b ctl nw ok field pressed) (fixture))
  (native-set-clipboard-text! b "copied")
  (check-equal? (native-clipboard-text b) "copied")
  (define got 'none)
  (parameterize ([current-file-choice (lambda (mode title dir name filters multiple?)
                                        (and (eq? mode 'save) (list (string-append "/tmp/" name))))])
    (native-window-choose-file! nw 'save (lambda (p) (set! got p)) #:name "notes.md" #:filters '(("Markdown" ("*.md")))))
  (check-equal? got 'none "the answer comes back as an event, on the host's thread")
  (drain! b)
  (check-equal? got '("/tmp/notes.md"))
  (native-window-choose-file! nw 'open (lambda (p) (set! got p)))
  (drain! b)
  (check-false got "cancelled"))

(test-case "the displays, and full screen on one of them: the root takes the display's size, and back"
  (define two (list (host-screen 0 0 1440 900 2) (host-screen 1440 0 1920 1080 1)))
  (define-values (b ctl) (make-test-backend #:screens two))
  (check-equal? (native-screens b) two)
  (define nw (open-native-window b (column (button "OK")) #:width 400 #:height 300 #:theme light-theme))
  (define h (car (ctl 'windows)))
  (drain! b)
  (define (root-size) (let ([r (element-bounds (root-element (native-window-root nw)))]) (list (rect-w r) (rect-h r))))
  ((backend-window-set-fullscreen! b) h 1)
  (drain! b)
  (check-equal? (ctl 'fullscreen h) 1)
  (check-equal? (root-size) '(1920 1080))
  ((backend-window-set-fullscreen! b) h #f)
  (drain! b)
  (check-false (ctl 'fullscreen h))
  (check-equal? (root-size) '(400 300)))
