#lang racket/base
;; What a frame may cost (rally #257), in work that is counted and not in time, so that a busy machine changes nothing: what
;; is allocated, what is painted again, how many looks and bitmaps are made. A frame that does twice the work fails here;
;; what a frame takes on a screen is for rally-tools/host-bench.rkt to say.
;;
;; The window is that benchmark's, 1200x800 at scale 2: 24 rows of a label, a field and a check box, beside a long list.
;; A budget is what was measured (macOS, Racket 9.3, 2026-12-22, in the comment) and about a quarter more. If one fails,
;; look for what the frame has begun to do before the number is raised, and say in the commit why it is. With RALLY_BUDGETS
;; set, the test prints what each frame used.
(require rackunit "pixels.rkt" racket/list
         "../rally/private/base/geom.rkt" "../rally/private/tree/element.rkt" "../rally/private/mechanisms/layout.rkt" "../rally/private/runtime/root.rkt" "../rally/private/mechanisms/item-source.rkt" "../rally/private/mechanisms/text-view-state.rkt" "../rally/private/theme/default.rkt"
         "../rally/private/controls/simple.rkt" "../rally/private/elements/text.rkt" "../rally/private/elements/text-field.rkt" "../rally/private/elements/text-view.rkt" "../rally/private/elements/list-view.rkt"
         "../rally/private/host/headless.rkt" "../rally/private/host/native/driver.rkt" "../rally/private/host/native/test-backend.rkt" (only-in "../rally/private/runtime/kept-look.rkt" looks-made)
         (only-in "../rally/private/drawing/color.rkt" rgba) (only-in "../rally/private/drawing/gfx.rkt" fill-rect! fill-rounded-rect!)
         (only-in "../rally/private/elements/image.rkt" canvas) (only-in "../rally/private/tree/signal.rkt" signal signal-update!) (only-in "../rally/private/runtime/view.rkt" keyed-children!))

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

(test-case "a window's edge is dragged: a frame of pixels a step"
  (define-values (b ctl) (make-test-backend #:scale 2))
  (define-values (tree field lv) (a-window))
  (define nw (open-native-window b tree #:width 1200 #:height 800 #:theme light-theme))
  (define h (car (ctl 'windows)))
  (define (turns!) (for ([_ 2]) (native-host-step! b #:timeout 0)))
  (define (presented) (car (car (ctl 'presents h))))
  (turns!)
  (define (drag! i) (ctl 'resize! h (- 1200 (* 4 (modulo i 20))) 800 2) (turns!))
  (check-budget "a step of a resize" (megabytes drag!) 5.2)                 ; 4.2: the frame's pixels, 15 MB, are the last one's memory
  (drag! 3)
  (define bm (presented))
  (check-equal? (list (image-width bm) (image-height bm)) '(1188 800))
  (define frames (length (ctl 'presents h)))
  (native-window-render! nw)
  (check-eq? (presented) bm "the same size, the same frame"))

;; Rows of a keyed list that move, all but the first few past the edge of what holds them. The same number of rows moves in forty
;; changes of 1,000 as in five of 8,000, which are to take about as much, and with rows times rows eight times as much (rally #448).
;; The processor's time is counted too, since the check of a contract may take it and allocate nothing. Each is over a tenth of a
;; second, which the clocks of all systems can tell, and what else the machine does falls on both.
(test-case "one row put first in a keyed list costs as much for each row, however many there are"
  (define (cost n changes shadow)
    (define items (signal (range n)))
    (define p (column))
    (keyed-children! p items #:key values #:make (lambda (_i) (row (canvas #f #:width 2 #:height 2) #:shadow shadow)))
    (define hl (make-headless p #:width 400 #:height 400 #:theme light-theme))
    (collect-garbage)
    (define bytes (current-memory-use 'cumulative)) (define ms (current-process-milliseconds)) (define gc (current-gc-milliseconds))
    (for ([i changes])
      (signal-update! items (lambda (l) (cons (- -1 i) l)))
      (headless-frame! hl))
    (values (- (current-memory-use 'cumulative) bytes) (- (current-process-milliseconds) ms (- (current-gc-milliseconds) gc))))
  (for ([shadow (in-list '(#f shadow-card))])
    (define-values (bytes ms) (cost 1000 40 shadow))
    (define-values (more-bytes more-ms) (cost 8000 5 shadow))
    (define (check-alike what a b)
      (when (getenv "RALLY_BUDGETS") (printf "a row put first, ~a, shadow ~a: ~a and ~a\n" what shadow a b))
      (check-true (< b (* 4 a)) (format "~a, shadow ~a: ~a in lists of 1,000 rows and ~a in lists of 8,000" what shadow a b)))
    (check-alike "bytes" bytes more-bytes)
    (check-alike "ms" ms more-ms)))
