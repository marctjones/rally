#lang racket/base
;; What a frame may cost (rally #257), in work that is counted and not in time, so that a busy machine changes nothing: what
;; is allocated, what is painted again, how many looks and bitmaps are made. A frame that does twice the work fails here;
;; what a frame takes on a screen is for tools/host-bench.rkt to say.
;;
;; The window is that benchmark's, 1200x800 at scale 2: 24 rows of a label, a field and a check box, beside a long list.
;; A budget is what was measured (macOS, Racket 9.3, 2026-12-22, in the comment) and about a quarter more. If one fails,
;; look for what the frame has begun to do before the number is raised, and say in the commit why it is. With RALLY_BUDGETS
;; set, the test prints what each frame used.
(require rackunit racket/class racket/draw racket/list
         "../geom.rkt" "../private/element.rkt" "../layout.rkt" "../root.rkt" "../item-source.rkt" "../text-view-state.rkt" "../theme/default.rkt"
         "../controls/simple.rkt" "../elements/text.rkt" "../elements/text-field.rkt" "../elements/text-view.rkt" "../elements/list-view.rkt"
         "../host/headless.rkt" "../host/native/driver.rkt" "../host/native/test-backend.rkt" "../private/surface-bitmap.rkt" (only-in "../private/kept-look.rkt" looks-made)
         (only-in "../color.rkt" rgba) (only-in "../gfx.rkt" image-gfx fill-rect! fill-rounded-rect!))

(define (a-field i) (text-field #:value (format "value ~a" i) #:width 260))
(define (a-list n) (list-view #:source (list-source (for/list ([i n]) (format "Row ~a: some text in a list" i))) #:grow 1))
(define (a-window #:rows [n 10000])
  (define fields (build-list 24 a-field))
  (define lv (a-list n))
  (define form (for/list ([i 24] [f (in-list fields)]) (row #:gap 8 (text (format "Setting ~a" i) #:width 100) f (checkbox (format "Option ~a" i)))))
  (values (row #:padding 10 #:gap 12 #:align 'stretch (apply column #:gap 4 #:align 'start form) lv) (car fields) lv))
(define (shown el) (make-headless el #:width 1200 #:height 800 #:scale 2 #:theme light-theme))

;; Megabytes allocated by one of (do! i), over 20 of them, after 8 that fill the caches.
(define (megabytes do!)
  (for ([i 8]) (do! i))
  (define before (current-memory-use 'cumulative))
  (for ([i (in-range 8 28)]) (do! i))
  (/ (- (current-memory-use 'cumulative) before) 20 1e6))
(define-check (check-budget what used most)
  (when (getenv "RALLY_BUDGETS") (printf "~a: ~a of ~a MB\n" what used most))
  (unless (<= used most) (fail-check (format "~a: ~a MB a frame, and the budget is ~a" what used most))))
(define (area rects) (for/sum ([r (in-list rects)]) (* (rect-w r) (rect-h r))))

(test-case "a key typed in a field"
  (define-values (tree field lv) (a-window))
  (define hl (shown tree)) (define r (headless-root hl))
  (root-focus! r field) (headless-frame! hl)
  (define (type! i) (root-key! r 'key-down (integer->char (+ 97 (modulo i 26)))) (headless-frame! hl))
  (check-budget "typing" (megabytes type!) 0.33)                          ; 0.26
  (define b (element-absolute-bounds field))
  (check-true (<= (area (type! 0)) (* 1.5 (+ (rect-w b) 6) (+ (rect-h b) 6))) "it repaints its field"))

(test-case "a list is scrolled by a wheel, at the same cost however long it is"
  (define (cost n)
    (define-values (tree field lv) (a-window #:rows n))
    (define hl (shown tree))
    (define b (element-absolute-bounds lv))
    (define (wheel! i) (root-pointer! (headless-root hl) 'wheel (+ (rect-x b) 50) (+ (rect-y b) 50) #:dy 3) (headless-frame! hl))
    (begin0 (megabytes wheel!)
            (check-true (<= (area (wheel! 0)) (* 1.05 (rect-w b) (rect-h b))) "it repaints the list alone")))
  (define short (cost 1000)) (define long (cost 50000))
  (check-budget "scrolling a list" short 0.95)                            ; 0.76
  (check-true (< long (* 1.25 short)) (format "1,000 rows: ~a MB; 50,000: ~a" short long)))

(test-case "a text view is scrolled by a wheel"
  (define v (text-view (text-document (apply string-append (for/list ([i 5000]) (format "Line ~a of a text that is long enough to scroll\n" i)))) #:grow 1))
  (define hl (shown (column #:padding 0 #:align 'stretch v)))
  (check-budget "scrolling a text"
                (megabytes (lambda (i) (root-pointer! (headless-root hl) 'wheel 400 400 #:dy 3) (headless-frame! hl)))
                3.0))                                                     ; 2.4

(test-case "the whole window is painted again: no look is made that is known"
  (define-values (tree field lv) (a-window))
  (define hl (shown tree)) (define r (headless-root hl))
  (define (repaint! i) (root-theme-changed! r) (headless-frame! hl))
  (check-budget "a full redraw" (megabytes repaint!) 8.0)                 ; 6.6
  (define before (looks-made))
  (repaint! 0)
  (check-equal? (looks-made) before))

(test-case "a window's edge is dragged: a frame and a bitmap a step, that cairo fills"
  (define-values (b ctl) (make-test-backend #:scale 2))
  (define-values (tree field lv) (a-window))
  (define nw (open-native-window b tree #:width 1200 #:height 800 #:theme light-theme))
  (define h (car (ctl 'windows)))
  (define (turns!) (for ([_ 2]) (native-host-step! b #:timeout 0)))
  (define (presented) (car (car (ctl 'presents h))))
  (turns!)
  (define (drag! i) (ctl 'resize! h (- 1200 (* 4 (modulo i 20))) 800 2) (turns!))
  (check-budget "a step of a resize" (megabytes drag!) 13.5)                ; 10.9, of which the bitmap counts for 3.8
  (drag! 3)
  (define bm (presented))
  (check-equal? (list (send bm get-width) (send bm get-height)) '(1188 800))
  (check-true (surface-bitmap? bm))
  (define frames (length (ctl 'presents h)))
  (native-window-render! nw)
  (check-eq? (presented) bm "the same size, the same bitmap"))

(test-case "a surface bitmap is drawn on, drawn and read as racket/draw's own is"
  (define (bytes-of bm) (define-values (w h) (values (send bm get-width) (send bm get-height)))
    (define px (make-bytes (* 16 w h))) (send bm get-argb-pixels 0 0 (* 2 w) (* 2 h) px #:unscaled? #t) px)
  (for ([alpha? '(#f #t)])
    (define mine (make-surface-bitmap 30 20 #:alpha? alpha? #:backing-scale 2))
    (define theirs (make-bitmap 30 20 alpha? #:backing-scale 2))
    (check-equal? (bytes-of mine) (bytes-of theirs) "as it is made")
    (define (draw! bm)
      (define g (image-gfx bm))
      (fill-rect! g "red" 2 2 10 10)
      (fill-rounded-rect! g (rgba 0 0 200 0.5) 6 5 18 12 4)
      bm)
    (check-equal? (bytes-of (draw! mine)) (bytes-of (draw! theirs)))
    (define (on-green bm)                                                 ; as an opacity layer is laid on a window
      (define to (make-bitmap 40 30 #f #:backing-scale 2)) (define dc (new bitmap-dc% [bitmap to]))
      (send dc set-background "green") (send dc clear) (send dc set-alpha 0.5) (send dc draw-bitmap bm 4 4)
      (bytes-of to))
    (check-equal? (on-green mine) (on-green theirs))
    (check-equal? (list (send mine has-alpha-channel?) (send mine is-color?) (send mine ok?) (send mine get-backing-scale))
                  (list alpha? #t #t 2.0))
    (check-true (and (send mine get-handle) #t))))
